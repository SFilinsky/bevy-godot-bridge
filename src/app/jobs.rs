//! Small jobs that Godot asks a `BevyApp` to do later.

use bevy::app::App;
use bevy::prelude::World;

struct Input<F>(F);

impl<F: FnOnce(&mut World) + 'static> AppAction for Input<F> {
    fn apply(self: Box<Self>, app: &mut App) {
        (self.0)(app.world_mut());
    }
}

/// One job that changes its `BevyApp`.
///
/// The job stays with one `BevyApp`, not every scene in the game.
pub trait AppAction: 'static {
    fn apply(self: Box<Self>, app: &mut App);
}

/// A first-in, first-out list of jobs waiting for Bevy.
#[derive(Default)]
pub struct ActionQueue {
    queue: Vec<Box<dyn AppAction>>,
}

impl ActionQueue {
    /// Adds a job for this `BevyApp` to run on its next update.
    pub fn add<A: AppAction>(&mut self, action: A) {
        self.queue.push(Box::new(action));
    }

    pub(super) fn input(&mut self, input: impl FnOnce(&mut World) + 'static) {
        self.add(Input(input));
    }

    pub(super) fn apply(&mut self, app: &mut App) {
        for action in self.queue.drain(..) {
            action.apply(app);
        }
    }

    /// Takes every pending mutation in submission order.
    pub fn drain(&mut self) -> Vec<Box<dyn AppAction>> {
        let pending = std::mem::take(&mut self.queue);
        return pending;
    }
}

#[cfg(test)]
mod tests {
    use super::{ActionQueue, App};
    use bevy::prelude::Resource;

    #[derive(Default, Resource)]
    struct Orders(Vec<u32>);

    #[test]
    fn captured_inputs_are_local_ordered_and_consumed_once() {
        let mut app = App::new();
        app.init_resource::<Orders>();
        let mut batch = ActionQueue::default();
        for order in [7, 3, 7] {
            batch.input(move |world| world.resource_mut::<Orders>().0.push(order));
        }
        assert!(app.world().resource::<Orders>().0.is_empty());
        batch.apply(&mut app);
        batch.apply(&mut app);
        assert_eq!(app.world().resource::<Orders>().0, [7, 3, 7]);
    }
}
