//! An attached view can change entities while retaining its authored nodes.
use super::metadata::EntityMeta;
use godot::classes::node::ProcessMode;
use godot::classes::{Node, Node3D, PackedScene};
use godot::obj::{Base, NewAlloc};
use godot::prelude::{Gd, GodotClass, godot_api};

#[derive(GodotClass)]
#[class(init, base=Node3D)]
pub struct PreparedEntityView {
    base: Base<Node3D>,
}

#[godot_api]
impl PreparedEntityView {
    #[signal]
    fn activated(entity: Gd<EntityMeta>);

    #[signal]
    fn released(entity: Gd<EntityMeta>);
}

#[derive(Default)]
pub struct PreparedViewReserve {
    available: Vec<PreparedViewSlot>,
}

pub struct PreparedViewSlot {
    pub view: Gd<PreparedEntityView>,
    pub identity: Gd<EntityMeta>,
}

impl PreparedViewSlot {
    fn new(mut view: Gd<PreparedEntityView>) -> Self {
        // Attach a fresh, unassigned identity while the view is still hidden.
        let identity = EntityMeta::new_alloc();
        view.add_child(&identity);
        Self { view, identity }
    }
}

impl PreparedViewReserve {
    pub fn prepare(
        scene: &Gd<PackedScene>,
        parent: &mut Gd<Node>,
    ) -> Option<PreparedViewSlot> {
        let root = scene.instantiate()?;
        let mut view = match root.try_cast::<PreparedEntityView>() {
            Ok(view) => view,
            Err(mut root) => {
                root.queue_free();
                return None;
            }
        };
        view.set_process_mode(ProcessMode::DISABLED);
        view.hide();
        let slot = PreparedViewSlot::new(view);
        parent.add_child(&slot.view);
        Some(slot)
    }

    pub fn take(&mut self) -> Option<PreparedViewSlot> {
        self.available.pop()
    }

    pub fn put(&mut self, slot: PreparedViewSlot) {
        self.available.push(slot);
    }

    pub fn park(&mut self, view: Gd<PreparedEntityView>) {
        self.available.push(PreparedViewSlot::new(view));
    }

    pub fn available(&self) -> usize {
        self.available.len()
    }

    pub fn clear(&mut self) {
        for mut slot in self.available.drain(..) {
            if slot.view.is_instance_valid() {
                slot.view.queue_free();
            }
        }
    }

    pub fn activate(view: &mut Gd<PreparedEntityView>, entity: &Gd<EntityMeta>) {
        view.set_process_mode(ProcessMode::INHERIT);
        view.signals().activated().emit(entity);
        view.show();
    }

    pub fn release(view: &mut Gd<PreparedEntityView>, mut entity: Gd<EntityMeta>) {
        view.hide();
        view.set_process_mode(ProcessMode::DISABLED);
        view.signals().released().emit(&entity);
        // The view can be reused before Godot processes deferred deletion.
        view.remove_child(&entity);
        entity.queue_free();
    }
}
