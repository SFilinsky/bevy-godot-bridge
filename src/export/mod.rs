//! Capture Bevy values for later delivery to Godot.

use crate::app::BevyAppSubsystem;
use bevy::prelude::{Fixed, Local, Res, Resource, Time};
use std::time::Duration;
use godot::classes::Node;
use godot::obj::{Gd, InstanceId};

/// Opt in before registering entity plugins only if all exported entities
/// change during fixed gameplay. Other profiles still export on every update.
#[derive(Resource)]
pub struct FixedEntityExports;

impl FixedEntityExports {
    /// Each producer keeps its position in Bevy's schedule. Grouping exporters
    /// into a new set changes which newly created entity receives the next ID.
    #[doc(hidden)]
    pub fn due(time: Res<Time<Fixed>>, mut last: Local<Option<Duration>>) -> bool {
        let now = time.elapsed();
        last.replace(now) != Some(now)
    }
}

pub(crate) mod publication;
pub(crate) mod state;

#[doc(hidden)]
pub mod profiling;
/// Ordered outgoing event and message queues.
pub mod queues;

/// One exporter's complete set of Godot stores. The registry decides when
/// references expire. Generated code supplies only the typed lookup.
#[doc(hidden)]
#[derive(Debug)]
pub struct StoreCache<T> {
    revision: Option<(InstanceId, u64)>,
    stores: Option<T>,
}

impl<T> Default for StoreCache<T> {
    fn default() -> Self {
        Self { revision: None, stores: None }
    }
}

impl<T> StoreCache<T> {
    pub fn resolve(&mut self, app: &BevyAppSubsystem, lookup: impl FnOnce(Gd<Node>) -> T) -> &mut T {
        let revision = app.store_revision();
        // Two missing revisions during scene entry never imply a match.
        if revision.is_none() || self.revision != revision {
            self.stores = None;
            self.revision = revision;
        }
        self.stores.get_or_insert_with(|| lookup(app.host_node()))
    }
}

#[cfg(test)]
mod export_tests {
    use super::{Duration, Fixed, FixedEntityExports, Resource, Time};
    use bevy::prelude::{App, IntoScheduleConfigs, PostUpdate, ResMut};

    #[derive(Resource, Default)]
    struct Count(usize);

    #[test]
    fn export_once_at_startup_and_once_after_any_number_of_ticks() {
        let mut app = App::new();
        app.init_resource::<Count>()
            .init_resource::<Time<Fixed>>()
            .add_systems(
                PostUpdate,
                (|mut count: ResMut<Count>| count.0 += 1).run_if(FixedEntityExports::due),
            );
        for (ticks, expected) in [(0, 1), (0, 1), (1, 2), (0, 2), (3, 3)] {
            for _ in 0..ticks {
                app.world_mut()
                    .resource_mut::<Time<Fixed>>()
                    .advance_by(Duration::from_millis(125));
            }
            app.update();
            assert_eq!(app.world().resource::<Count>().0, expected);
        }
    }
}
