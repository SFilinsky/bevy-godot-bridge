//! The host lends its world to one fixed gameplay calculation at a time.
//! Return even a failed world to the host so it drops Godot values on their owner.
use super::output::{Lines, drain, print_to_host, set_worker_output, verbose_output};
use crate::performance::layer::enter_app_scope;
use godot::sys::is_godot_initialized;
use bevy::app::FixedUpdate;
use bevy::prelude::World;
use std::mem::swap;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::mpsc::{Receiver, SyncSender, TryRecvError, sync_channel};
use std::thread::{Builder, JoinHandle, Result as ThreadResult};
use std::time::{Duration, Instant};

struct Request {
    world: Box<World>,
    sequence: u64,
    submitted: Instant,
}

struct ResultBatch {
    request: Request,
    result: ThreadResult<()>,
    work: Duration,
    ready: Instant,
    lines: Lines,
}

#[derive(Default, Debug)]
pub(super) struct Timing {
    pub work: Duration,
    pub wake: Duration,
    pub wait: Option<Duration>,
    pub spare: Duration,
}

pub(super) struct Worker {
    send: Option<SyncSender<Request>>,
    receive: Receiver<ResultBatch>,
    thread: Option<JoinHandle<()>>,
    spare: Option<Box<World>>,
}

impl Worker {
    pub fn spawn(scope: u64) -> Self {
        let (send, input) = sync_channel::<Request>(1);
        let (output, receive) = sync_channel(1);
        let verbose = is_godot_initialized() && verbose_output();
        let thread = Builder::new()
            .name(format!("bevy-gameplay-{scope}"))
            .stack_size(8 * 1024 * 1024)
            .spawn(move || {
                set_worker_output(verbose);
                let _scope = enter_app_scope(scope);
                while let Ok(mut request) = input.recv() {
                    let start = Instant::now();
                    let result = catch_unwind(AssertUnwindSafe(|| {
                        request.world.run_schedule(FixedUpdate);
                    }));
                    let ready = Instant::now();
                    let work = ready.duration_since(start);
                    let failed = result.is_err();
                    if output.send(ResultBatch { request, result, work, ready, lines: drain() }).is_err() || failed {
                        break;
                    }
                }
            })
            .expect("cannot start simulation worker");
        Self { send: Some(send), receive, thread: Some(thread), spare: Some(Box::default()) }
    }

    pub fn busy(&self) -> bool {
        self.spare.is_none()
    }

    pub fn submit(&mut self, world: &mut World, sequence: u64) {
        let mut slot = self.spare.take().expect("previous update still in flight");
        swap(world, &mut slot);
        if let Err(error) = self.send.as_ref().unwrap().send(Request { world: slot, sequence, submitted: Instant::now() }) {
            let mut slot = error.0.world;
            swap(world, &mut slot);
            self.spare = Some(slot);
            panic!("simulation worker stopped before update {sequence}");
        }
    }

    pub fn collect(&mut self, world: &mut World, sequence: u64) -> Timing {
        assert!(self.busy());
        let boundary = Instant::now();
        let (batch, wait) = match self.receive.try_recv() {
            Ok(batch) => (batch, None),
            Err(TryRecvError::Empty) => {
                let batch = self.receive.recv().expect("worker stopped during update");
                (batch, Some(boundary.elapsed()))
            }
            Err(TryRecvError::Disconnected) => panic!("worker stopped before returning the world"),
        };
        let Request { world: mut slot, sequence: returned, submitted } = batch.request;
        swap(world, &mut slot);
        self.spare = Some(slot);
        assert_eq!(sequence, returned, "out-of-order simulation result");
        for (error, line) in batch.lines {
            print_to_host(error, format_args!("{line}"));
        }
        if let Err(error) = batch.result {
            resume_unwind(error);
        }
        let wake = batch.ready.duration_since(submitted).saturating_sub(batch.work);
        Timing { work: batch.work, wake, wait, spare: boundary.saturating_duration_since(batch.ready) }
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        // Closing input wakes an idle thread. Output holds one complete result
        // even if the host unwinds without collecting it.
        self.send.take();
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}
