//! Typed marker for the root of one authored bridge scene.

use super::registration::discover;
use crate::prelude::{BevyApp, InitializationCoordinator};
use godot::classes::notify::NodeNotification;
use godot::obj::InstanceId;
use godot::prelude::*;
use std::cell::Cell;
use std::collections::HashMap;
observe! {
    use crate::performance::requested;
    use crate::performance::startup::{begin_level, end_level, tree_ready};
}

/// Marks the nearest scene root used to resolve scene-local bridge nodes.
#[derive(GodotClass)]
#[class(init, base=Node)]
pub struct SceneRoot {
    pub(super) entering_services: Option<Vec<InstanceId>>,
    pub(super) entering_children: Option<HashMap<InstanceId, i32>>,
    // A cached child belongs to this level only. Its instance ID does not keep it alive.
    root_scripts: Cell<Option<(i32, InstanceId)>>,
    #[base]
    base: Base<Node>,
}

impl SceneRoot {
    /// Remember only successful lookups. A child can enter before Godot
    /// sends the change notification, so check the child count as well.
    pub(super) fn cached_scripts(&self, count: i32) -> Option<InstanceId> {
        self.root_scripts.get().filter(|(n, _)| *n == count).map(|(_, id)| id)
    }

    pub(super) fn remember_scripts(&self, count: i32, id: InstanceId) {
        self.root_scripts.set(Some((count, id)));
    }

    /// Walks parent nodes to find the nearest authored `SceneRoot`.
    pub fn resolve_as_parent(host: &Gd<Node>) -> Option<Gd<SceneRoot>> {
        let mut current: Option<Gd<Node>> = Some(host.clone());

        while let Some(node) = current {
            if let Ok(scene_root) = node.clone().try_cast::<SceneRoot>() {
                return Some(scene_root);
            }
            current = node.get_parent();
        }

        None
    }

    /// Finds nodes below this scene without entering a nested `SceneRoot`.
    ///
    /// A nested scene owns its own bridge nodes. Call this when a lookup must
    /// stay inside the nearest authored scene.
    pub fn collect_descendants<T>(root: Gd<SceneRoot>) -> Vec<Gd<T>>
    where
        T: GodotClass + Inherits<Node>,
    {
        fn visit<T>(node: Gd<Node>, result: &mut Vec<Gd<T>>)
        where
            T: GodotClass + Inherits<Node>,
        {
            for child_index in 0..node.get_child_count() {
                let Some(child) = node.get_child(child_index) else {
                    continue;
                };
                if child.clone().try_cast::<SceneRoot>().is_ok() {
                    continue;
                }
                if let Ok(typed_child) = child.clone().try_cast::<T>() {
                    result.push(typed_child);
                }
                visit(child, result);
            }
        }

        let mut result = Vec::new();
        visit(root.upcast::<Node>(), &mut result);
        result
    }
}

// Godot sends notifications to every class even if a level script overrides _ready().
#[godot_api]
impl INode for SceneRoot {
    fn on_notification(&mut self, what: NodeNotification) {
        match what {
            NodeNotification::CHILD_ORDER_CHANGED => self.root_scripts.set(None),
            NodeNotification::ENTER_TREE => {
                observe! {
                    if requested() {
                        begin_level(self.to_gd().instance_id().to_i64());
                    }
                }
                // Seed only the two service types that early startup callers need.
                let branch = self.base().clone();
                let mut ids: Vec<_> = discover::<BevyApp>(&branch, true)
                    .iter()
                    .map(Gd::instance_id)
                    .collect();
                ids.extend(
                    discover::<InitializationCoordinator>(&branch, true)
                        .iter()
                        .map(Gd::instance_id),
                );
                self.entering_services = Some(ids);
                // Remember the authored shape once. Early lookup can detect branches
                // added by entry callbacks without rediscovering an unchanged level.
                let mut child_map = HashMap::new();
                let mut pending_list = vec![branch];
                while let Some(node) = pending_list.pop() {
                    let child_list: Vec<_> = node.get_children().iter_shared().collect();
                    child_map.insert(node.instance_id(), node.get_child_count());
                    pending_list.extend(child_list);
                }
                self.entering_children = Some(child_map);
            }
            NodeNotification::POST_ENTER_TREE => {
                self.entering_services = None;
                self.entering_children = None;
            }
            NodeNotification::READY => {
                observe! { tree_ready(self.to_gd().instance_id().to_i64()); }
            }
            NodeNotification::EXIT_TREE => {
                self.entering_services = None;
                self.entering_children = None;
                observe! { end_level(self.to_gd().instance_id().to_i64()); }
            }
            _ => {}
        }
    }
}

#[godot_api]
impl SceneRoot {
    #[func]
    pub fn resolve_as_parent_or_null(host: Gd<Node>) -> Option<Gd<SceneRoot>> {
        Self::resolve_as_parent(&host)
    }
}
