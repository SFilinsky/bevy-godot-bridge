//! While presenting the scene, Godot can use published data. Return the world at the next
//! update, or sooner if a host query actually needs it. A shared lookup may
//! collect once, but only exclusive access can start another calculation.
use super::{Pipeline, TickWork};
use bevy::app::App;
use std::cell::{Cell, OnceCell};
use std::panic::Location;

pub(in crate::app) struct Frame {
    pub app: App,
    pub pipeline: Option<Pipeline>,
}

pub(in crate::app) struct Host {
    ready: OnceCell<Box<Frame>>,
    in_flight: Cell<Option<Box<Frame>>>,
}

impl Host {
    pub fn new(app: App) -> Self {
        Self {
            ready: OnceCell::from(Box::new(Frame { app, pipeline: None })),
            in_flight: Cell::default(),
        }
    }

    pub fn active(&self) -> bool {
        self.ready.get().is_none_or(|frame| frame.pipeline.is_some())
    }

    /// A query can inspect the scene's tick after publication, even if a
    /// different caller already collected the worker's result.
    pub fn needs_publication(&self) -> bool {
        self.ready.get().is_none_or(|frame| {
            frame.pipeline.as_ref().and_then(|p| p.pending.as_ref())
                .is_some_and(|update| update.ticks != TickWork::Empty)
        })
    }

    pub fn submit(&mut self) {
        // A second submission without another update must leave the same work in flight.
        let Some(frame) = self.ready.get_mut() else { return };
        let Some(pipeline) = &mut frame.pipeline else { return };
        pipeline.submit(frame.app.world_mut());
        if pipeline.busy() {
            self.in_flight.set(self.ready.take());
        }
    }

    #[track_caller]
    pub fn get(&self) -> &Frame {
        let demand = Location::caller();
        self.ready.get_or_init(|| {
            let mut frame = self.in_flight.take().expect("failed gameplay update");
            let pipeline = frame.pipeline.as_mut().unwrap();
            pipeline.collect(frame.app.world_mut());
            if pipeline.pending.as_ref().and_then(|pending| pending.timing.as_ref())
                .is_some_and(|timing| timing.wait.is_some())
            {
                eprintln!("bridge_wait update={} requested_at={demand}", pipeline.submitted);
            }
            frame
        })
    }

    #[track_caller]
    pub fn get_mut(&mut self) -> &mut Frame {
        if self.ready.get().is_none() {
            self.get();
        }
        self.ready.get_mut().unwrap()
    }
}
