//! One update per active Godot process. Only the fixed gameplay schedule may
//! borrow the world during presentation. The host owns all input and output code.
pub(crate) mod output;
pub(super) mod host;
mod stages;
#[cfg(test)]
mod tests;
mod worker;

use self::stages::{Stages, TickWork};
use self::worker::{Timing, Worker};
use bevy::app::{App, FixedUpdate};
use bevy::ecs::schedule::ApplyDeferred;
use std::any::TypeId;
use bevy::prelude::{Fixed, Resource, Time, World};
use std::env::{var, var_os};
use std::time::{Duration, Instant};

/// Opt in only after checking that FixedUpdate uses no engine objects and
/// that the profile has a single Bevy world and the standard fixed loop.
#[derive(Resource)]
pub struct FrameOverlap;

#[derive(Clone, Copy, PartialEq, Debug)]
pub(super) enum Mode {
    Inline,
    Parallel,
}

impl Mode {
    pub fn requested() -> Option<Self> {
        match var("BEVY_FRAME_MODE").as_deref() {
            Ok("parallel") => Some(Self::Parallel),
            Ok("inline") => Some(Self::Inline),
            Ok("sequential") | Err(_) => None,
            Ok(other) => panic!("invalid BEVY_FRAME_MODE: {other}"),
        }
    }
}

struct Pending {
    frame: u64,
    prefix: Duration,
    ticks: TickWork,
    timing: Option<Timing>,
}

pub(super) struct Pipeline {
    stages: Stages,
    worker: Option<Worker>,
    pending: Option<Pending>,
    submitted: u64,
    completed: u64,
    ticks: u64,
    waits: u64,
    inline_fallbacks: u64,
    max_wait: Duration,
    total_wait: Duration,
    trace: bool,
}

impl Pipeline {
    /// Startup initializes the schedule on the scene thread. Detect newly
    /// registered scene-only systems here, even when their conditions are false.
    pub fn ready(app: &App) -> Result<bool, String> {
        let Some(schedule) = app.get_schedule(FixedUpdate) else { return Ok(false) };
        let Ok(systems) = schedule.systems() else { return Ok(false) };
        for (_, system) in systems {
            // Bevy inserts ApplyDeferred as a marker. Its executor flushes
            // queued commands at this point instead of running the marker.
            if !system.is_send() && system.system_type() != TypeId::of::<ApplyDeferred>() {
                return Err(format!("FixedUpdate system {} needs the scene thread. Move it to FixedPreUpdate or FixedPostUpdate before enabling overlap.", system.name()));
            }
        }
        Ok(true)
    }

    pub fn new(world: &World, scope: u64, mode: Mode) -> Self {
        Self {
            stages: Stages::from_world(world),
            worker: (mode == Mode::Parallel).then(|| Worker::spawn(scope)),
            pending: None,
            submitted: 0,
            completed: 0,
            ticks: 0,
            waits: 0,
            inline_fallbacks: 0,
            max_wait: Duration::ZERO,
            total_wait: Duration::ZERO,
            trace: var_os("BEVY_FRAME_TRACE").is_some(),
        }
    }

    pub fn busy(&self) -> bool {
        self.worker.as_ref().is_some_and(Worker::busy)
    }

    pub fn begin(&mut self, world: &mut World, frame: u64) {
        assert!(self.pending.is_none());
        let start = Instant::now();
        let ticks = self.stages.begin(world);
        self.submitted += 1;
        self.pending = Some(Pending { frame, prefix: start.elapsed(), ticks, timing: None });
    }

    pub fn submit(&mut self, world: &mut World) {
        let Some(pending) = &mut self.pending else { return };
        if pending.ticks != TickWork::Split || pending.timing.is_some() {
            return;
        }
        let Some(worker) = &mut self.worker else { return };
        if !worker.busy() {
            Stages::enter_tick(world);
            worker.submit(world, self.submitted);
        }
    }

    pub fn collect(&mut self, world: &mut World) {
        let Some(worker) = &mut self.worker else { return };
        if worker.busy() {
            let timing = worker.collect(world, self.submitted);
            self.pending.as_mut().unwrap().timing = Some(timing);
        }
    }

    pub fn finish(&mut self, world: &mut World, frame: u64) -> Option<Duration> {
        self.collect(world);
        let pending = self.pending.take()?;
        // The inline comparison uses the same schedule and input cutoff.
        let timing = match pending.timing {
            Some(timing) => timing,
            None if pending.ticks == TickWork::Split => {
                self.inline_fallbacks += u64::from(self.worker.is_some());
                Stages::enter_tick(world);
                let start = Instant::now();
                world.run_schedule(FixedUpdate);
                Timing { work: start.elapsed(), ..Timing::default() }
            }
            None => Timing::default(),
        };
        let start = Instant::now();
        self.stages.finish(world, pending.ticks);
        let suffix = start.elapsed();
        self.completed += 1;
        assert_eq!(self.submitted, self.completed);
        if pending.ticks == TickWork::Split {
            self.ticks += 1;
            if let Some(wait) = timing.wait {
                self.waits += 1;
                self.max_wait = self.max_wait.max(wait);
                self.total_wait += wait;
            }
            if self.trace || timing.wait.is_some() {
                eprintln!("bridge_tick issued={} presented={} update={} split_tick={} fixed_us={} wake_us={} prefix_us={} work_us={} suffix_us={} spare_us={} late={} wait_us={}",
                    pending.frame, frame, self.completed, self.ticks, world.resource::<Time<Fixed>>().elapsed().as_micros(),
                    timing.wake.as_micros(), pending.prefix.as_micros(), timing.work.as_micros(),
                    suffix.as_micros(), timing.spare.as_micros(), timing.wait.is_some(),
                    timing.wait.unwrap_or_default().as_micros());
            }
        }
        Some(pending.prefix + timing.work + suffix)
    }

    pub fn report(&self) {
        eprintln!("bridge_frames worker={} submitted={} completed={} split_ticks={} waits={} max_wait_us={} total_wait_us={} inline_fallbacks={}",
            self.worker.is_some(), self.submitted, self.completed, self.ticks, self.waits,
            self.max_wait.as_micros(), self.total_wait.as_micros(), self.inline_fallbacks);
    }
}
