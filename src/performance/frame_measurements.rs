//! Work performed inside a Godot process frame. Timers belong to the code doing the work.
use godot::builtin::VarDictionary;

#[derive(Clone, Copy)]
pub(crate) struct UpdateTiming {
    pub milliseconds: f64,
    pub fixed_steps: u32,
}

#[derive(Clone, Copy)]
pub(crate) struct DeliveryTiming {
    pub milliseconds: f64,
    pub queue_wait_usec: u64,
}

#[derive(Clone, Copy, Default)]
pub(crate) struct FrameMeasurements {
    pub update: Option<UpdateTiming>,
    pub delivery: Option<DeliveryTiming>,
}

impl FrameMeasurements {
    pub fn to_dictionary(self) -> VarDictionary {
        let mut row = VarDictionary::new();
        if let Some(update) = self.update {
            row.set("bevy_update_ms", update.milliseconds);
            row.set("fixed_steps", update.fixed_steps);
        }
        if let Some(delivery) = self.delivery {
            row.set("godot_delivery_ms", delivery.milliseconds);
            row.set(
                "delivery_queue_wait_ms",
                delivery.queue_wait_usec as f64 / 1000.0,
            );
        }
        row
    }
}
