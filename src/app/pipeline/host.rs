//! While Godot draws it may never ask for the world. Return it at the next
//! update, or sooner if a host query actually needs it. A shared lookup may
//! collect once, but only exclusive access can start another calculation.
use super::Pipeline;
use bevy::app::App;
use std::cell::{Cell, OnceCell};
use std::panic::Location;

pub(in crate::app) struct Frame {
    pub app: App,
    pub pipeline: Option<Pipeline>,
}

#[derive(Default)]
pub(in crate::app) struct Host {
    ready: OnceCell<Box<Frame>>,
    drawing: Cell<Option<Box<Frame>>>,
}

impl Host {
    pub fn new(app: App) -> Self {
        Self {
            ready: OnceCell::from(Box::new(Frame { app, pipeline: None })),
            drawing: Cell::default(),
        }
    }

    pub fn active(&self) -> bool {
        self.ready.get().is_none_or(|frame| frame.pipeline.is_some())
    }

    pub fn submit(&mut self) {
        // A second draw without another update must leave the same work in flight.
        let Some(frame) = self.ready.get_mut() else { return };
        let Some(pipeline) = &mut frame.pipeline else { return };
        pipeline.submit(frame.app.world_mut());
        if pipeline.busy() {
            self.drawing.set(self.ready.take());
        }
    }

    #[track_caller]
    pub fn get(&self) -> &Frame {
        let demand = Location::caller();
        self.ready.get_or_init(|| {
            let mut frame = self.drawing.take().expect("failed gameplay update");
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
