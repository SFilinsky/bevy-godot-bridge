//! Resolves the scene-local container for root-level Godot scripts.

use crate::scene::children::collect_children;
use crate::scene::scene_root::SceneRoot;
use godot::global::godot_error;
use godot::prelude::*;

/// Explains why a scene-local [`RootScripts`] node could not be resolved.
#[derive(Debug)]
pub enum RootScriptsLookupError {
    MissingInParentChain,
    MissingSceneRoot,
    MissingUnderSceneRoot,
    MultipleUnderSceneRoot,
}

impl std::fmt::Display for RootScriptsLookupError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RootScriptsLookupError::MissingInParentChain => {
                write!(f, "No RootScripts found in host parent chain")
            }
            RootScriptsLookupError::MissingSceneRoot => {
                write!(f, "No SceneRoot found in host parent chain")
            }
            RootScriptsLookupError::MissingUnderSceneRoot => {
                write!(
                    f,
                    "No RootScripts found as direct child of resolved SceneRoot"
                )
            }
            RootScriptsLookupError::MultipleUnderSceneRoot => {
                write!(
                    f,
                    "Multiple RootScripts nodes found under resolved SceneRoot"
                )
            }
        }
    }
}

/// Authored Godot node that groups scene-root behavior scripts.
///
/// The bridge resolves this node from a host by walking ancestors, then by
/// looking for the unique direct child of the nearest [`SceneRoot`].
#[derive(GodotClass)]
#[class(init, base = Node)]
pub struct RootScripts {
    #[base]
    base: Base<Node>,
}

impl RootScripts {
    // A container in the parent chain wins even above a nested scene. Keep
    // the nearest scene as a fallback so we only walk the chain once.
    fn find(host: &Gd<Node>) -> Result<Gd<RootScripts>, RootScriptsLookupError> {
        let mut current = Some(host.clone());
        let mut nearest = None;
        while let Some(node) = current {
            let node = match node.try_cast::<RootScripts>() {
                Ok(scripts) => return Ok(scripts),
                Err(node) => node,
            };
            if nearest.is_none() {
                nearest = node.clone().try_cast::<SceneRoot>().ok();
            }
            current = node.get_parent();
        }
        let scene_root = nearest.ok_or(RootScriptsLookupError::MissingSceneRoot)?;

        let count = scene_root.get_child_count();
        if let Some(id) = scene_root.bind().cached_scripts(count)
            && let Ok(scripts) = Gd::<RootScripts>::try_from_instance_id(id)
        {
            return Ok(scripts);
        }

        let mut nodes = collect_children::<RootScripts>(scene_root.clone().upcast::<Node>(), false);

        if nodes.is_empty() {
            return Err(RootScriptsLookupError::MissingUnderSceneRoot);
        }

        if nodes.len() > 1 {
            return Err(RootScriptsLookupError::MultipleUnderSceneRoot);
        }

        let scripts = nodes.remove(0);
        scene_root.bind().remember_scripts(count, scripts.instance_id());
        Ok(scripts)
    }

    pub fn resolve<T>(host: &Gd<T>) -> Result<Gd<RootScripts>, RootScriptsLookupError>
    where
        T: GodotClass + Inherits<Node>,
    {
        let host_node: Gd<Node> = host.clone().upcast();

        let result = Self::find(&host_node);

        if let Err(err) = &result {
            let host_path = if host_node.is_inside_tree() {
                host_node.get_path().to_string()
            } else {
                "<detached host>".to_string()
            };

            godot_error!(
                "RootScripts::resolve() failed for host '{}': {}",
                host_path,
                err
            );
        }

        result
    }
}

#[godot_api]
impl RootScripts {
    #[func]
    pub fn resolve_or_null(host: Gd<Node>) -> Option<Gd<RootScripts>> {
        Self::resolve(&host).ok()
    }
}
