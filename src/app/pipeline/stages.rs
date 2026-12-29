//! Split a normal Bevy update around the part that uses only gameplay data.
//! Startup and catch-up still use Bevy's complete schedules.
use bevy::app::{FixedMainScheduleOrder, FixedUpdate, MainScheduleOrder, RunFixedMainLoop};
use bevy::ecs::schedule::{InternedScheduleLabel, ScheduleLabel};
use bevy::prelude::{Fixed, Time, Virtual, World};
use std::mem::swap;

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum TickWork {
    Empty,
    Split,
    CatchUp,
}

pub(super) struct Stages {
    before: Vec<InternedScheduleLabel>,
    after: Vec<InternedScheduleLabel>,
    tick_start: Vec<InternedScheduleLabel>,
    tick_end: Vec<InternedScheduleLabel>,
}

impl Stages {
    pub fn from_world(world: &World) -> Self {
        let main = &world.resource::<MainScheduleOrder>().labels;
        let fixed = &world.resource::<FixedMainScheduleOrder>().labels;
        let boundary = main.iter().position(|&s| s == RunFixedMainLoop.intern()).expect("missing fixed loop");
        let tick = fixed.iter().position(|&s| s == FixedUpdate.intern()).expect("missing fixed gameplay");
        Self {
            before: main[..boundary].to_vec(),
            after: main[boundary + 1..].to_vec(),
            tick_start: fixed[..tick].to_vec(),
            tick_end: fixed[tick + 1..].to_vec(),
        }
    }

    pub fn begin(&mut self, world: &mut World) -> TickWork {
        // Time, state transitions and requests must use the original order.
        run(world, &self.before);
        let fixed = world.resource::<Time<Fixed>>();
        let due = fixed.overstep() + world.resource::<Time<Virtual>>().delta();
        let step = fixed.timestep();
        if due < step || due >= step * 2 {
            // Let Bevy finish every catch-up tick before starting the next one.
            world.run_schedule(RunFixedMainLoop);
            return if due < step { TickWork::Empty } else { TickWork::CatchUp };
        }

        // Let Bevy advance the clock itself. Only stop after reading fixed inputs.
        let previous = fixed.elapsed();
        swap(&mut self.tick_start, &mut world.resource_mut::<FixedMainScheduleOrder>().labels);
        world.run_schedule(RunFixedMainLoop);
        swap(&mut self.tick_start, &mut world.resource_mut::<FixedMainScheduleOrder>().labels);
        assert_eq!(world.resource::<Time<Fixed>>().elapsed(), previous + step);
        TickWork::Split
    }

    pub fn enter_tick(world: &mut World) {
        *world.resource_mut::<Time>() = world.resource::<Time<Fixed>>().as_generic();
    }

    pub fn finish(&self, world: &mut World, ticks: TickWork) {
        if ticks == TickWork::Split {
            run(world, &self.tick_end);
            *world.resource_mut::<Time>() = world.resource::<Time<Virtual>>().as_generic();
        }
        run(world, &self.after);
        world.clear_trackers();
    }
}

fn run(world: &mut World, labels: &[InternedScheduleLabel]) {
    for &label in labels {
        let _ = world.try_run_schedule(label);
    }
}
