//! Capture Bevy values for later delivery to Godot.

use crate::app::BevyAppSubsystem;
use godot::classes::Node;
use godot::obj::{Gd, InstanceId};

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
