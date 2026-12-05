//! Raw completed-update samples; Godot owns window calculations and wording.
use godot::builtin::{PackedByteArray, PackedFloat64Array, PackedInt64Array};
use godot::classes::RefCounted;
use godot::obj::{Base, Gd, NewGd};
use godot::prelude::GodotClass;
observe! { use crate::performance::update_history::UpdateHistory; }

/// Parallel arrays share an index. Sequence gaps mean unavailable observations.
#[derive(GodotClass)]
#[class(init, base = RefCounted)]
pub struct BevyUpdateSnapshot {
    base: Base<RefCounted>,
    #[var]
    available: bool,
    #[var]
    now_seconds: f64,
    #[var]
    retained_since_seconds: f64,
    #[var]
    sequence_list: PackedInt64Array,
    #[var]
    end_seconds_list: PackedFloat64Array,
    #[var]
    duration_ms_list: PackedFloat64Array,
    /// A 1 marks an update that ran at least one fixed simulation step.
    #[var]
    ran_fixed_simulation_list: PackedByteArray,
    #[var]
    process_frame_list: PackedInt64Array,
    #[var]
    fixed_steps_list: PackedInt64Array,
}

impl BevyUpdateSnapshot {
    pub(crate) fn unavailable() -> Gd<Self> {
        Self::new_gd()
    }
}

observe! {
    impl BevyUpdateSnapshot {
        pub(crate) fn read(history: &UpdateHistory, after_sequence: i64) -> Gd<Self> {
            let mut result = Self::new_gd();
            {
                let mut target = result.bind_mut();
                target.available = history.enabled();
                target.now_seconds = history.now_seconds();
                target.retained_since_seconds = history.retained_since_seconds();
                for sample in history.samples_after(after_sequence.max(0) as u64) {
                    target.sequence_list.push(sample.sequence as i64);
                    target.end_seconds_list.push(sample.end_seconds);
                    target.duration_ms_list.push(sample.timing.milliseconds);
                    target.ran_fixed_simulation_list.push(u8::from(sample.timing.fixed_steps > 0));
                    target.process_frame_list.push(sample.frame as i64);
                    target.fixed_steps_list.push(i64::from(sample.timing.fixed_steps));
                }
            }
            result
        }
    }
}
