use bevy::prelude::Component;
use godot::{
    classes::{Node, Resource},
    obj::{Gd, Inherits, InstanceId, RawGd},
    sys::GodotFfi,
};

/// Lets Bevy remember a Godot node without owning it.
///
/// Use this for nodes that Godot creates and destroys. Do not make two mutable
/// references to the same Godot node from Bevy.
#[derive(Debug, Component, Clone)]
pub struct ErasedGd {
    instance_id: InstanceId,
}

impl ErasedGd {
    /// Returns the saved node as `T`, or panics if Godot already freed it.
    pub fn get<T: Inherits<Node>>(&mut self) -> Gd<T> {
        self.try_get()
            .unwrap_or_else(|| panic!("failed to get godot ref as {}", std::any::type_name::<T>()))
    }

    /// Tries to return the saved node as `T`.
    ///
    /// # Safety
    /// Do not make duplicate mutable references to the same Godot object.
    pub fn try_get<T: Inherits<Node>>(&mut self) -> Option<Gd<T>> {
        Gd::try_from_instance_id(self.instance_id).ok()
    }

    /// Saves a Godot node so Bevy can find it later.
    ///
    /// # Safety
    /// Do not make duplicate mutable references to the same Godot node. Godot
    /// nodes are not safe to change from more than one place at once.
    pub fn new<T: Inherits<Node>>(reference: Gd<T>) -> Self {
        Self {
            instance_id: reference.instance_id(),
        }
    }
}

/// Lets Bevy keep a Godot resource alive.
///
/// Unlike [`ErasedGd`], this type keeps the Godot resource alive until Bevy
/// drops it.
#[derive(Debug, bevy::prelude::Resource)]
pub struct ErasedGdResource {
    resource_id: InstanceId,
}

impl ErasedGdResource {
    /// Returns the referenced Godot resource, panicking if it was freed unexpectedly.
    pub fn get(&mut self) -> Gd<Resource> {
        self.try_get().unwrap()
    }

    /// Attempts to return the referenced Godot resource.
    pub fn try_get(&mut self) -> Option<Gd<Resource>> {
        Gd::try_from_instance_id(self.resource_id).ok()
    }

    /// Stores a reference-counted Godot resource so Bevy can keep using it.
    pub fn new(reference: Gd<Resource>) -> Self {
        let resource_id = reference.instance_id();
        // Keep this reference alive while Bevy stores only the instance ID.
        std::mem::forget(reference);
        Self { resource_id }
    }
}

impl Clone for ErasedGdResource {
    fn clone(&self) -> Self {
        Self::new(Gd::from_instance_id(self.resource_id))
    }
}

impl Drop for ErasedGdResource {
    fn drop(&mut self) {
        let reference = self.get();
        // The temporary lookup has its own reference. The raw lookup does not
        // add one, so its drop returns the reference saved by new().
        // SAFETY: reference keeps this pointer alive and always points to a Resource.
        let retained = unsafe { RawGd::<Resource>::new_from_sys(reference.obj_sys().cast()) };
        drop(retained);
    }
}
