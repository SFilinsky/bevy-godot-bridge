//! Code used by `export_composed!`.
//!
//! This macro keeps Godot up to date with the current state of a Bevy entity.
//! For example, Godot can read its current health or faction. It does not keep
//! every change in history, so it is not the right tool for one-time events.

use heck::{ToSnakeCase, ToUpperCamelCase};
use proc_macro::TokenStream;
use proc_macro2::{Span, TokenStream as TokenStream2};
use quote::{format_ident, quote};
use std::collections::HashSet;
use syn::{
    Ident, LitStr, Path, Result, Token, Type, bracketed,
    parse::{Parse, ParseStream},
    parse_macro_input,
};

#[derive(Clone)]
struct ComponentSpec {
    cfg_ty: Type,
    binding_ident: Ident,
    state_alias_ident: Ident,
    state_store_var_ident: Ident,
    state_store_bind_ident: Ident,
}

struct Spec {
    tag: Path,
    module_ident: Ident,
    exporter_ident: Ident,
    spawner_ident: Ident,
    plugin_ident: Ident,
    system_ident: Ident,
    exporter_accessor_ident: Ident,
    exporter_accessor_impl_ident: Ident,
    required: Vec<ComponentSpec>,
    optional: Vec<ComponentSpec>,
    all: Vec<ComponentSpec>,
}

impl Parse for Spec {
    fn parse(input: ParseStream) -> Result<Self> {
        let mut name_lit: Option<LitStr> = None;
        let mut tag: Option<Path> = None;
        let mut items: Option<Vec<Type>> = None;

        while !input.is_empty() {
            let key: Ident = input.parse()?;
            input.parse::<Token![:]>()?;

            match key.to_string().as_str() {
                "name" => name_lit = Some(input.parse()?),
                "tag" => tag = Some(input.parse()?),
                "components" => {
                    let list;
                    bracketed!(list in input);

                    let mut out: Vec<Type> = Vec::new();
                    while !list.is_empty() {
                        out.push(list.parse::<Type>()?);
                        if list.peek(Token![,]) {
                            list.parse::<Token![,]>()?;
                        } else {
                            break;
                        }
                    }
                    items = Some(out);
                }
                other => {
                    return Err(syn::Error::new(
                        key.span(),
                        format!("unknown key `{other}`; expected `name`, `tag`, `components`"),
                    ));
                }
            }

            if input.peek(Token![,]) {
                input.parse::<Token![,]>()?;
            }
        }

        let name_lit = name_lit
            .ok_or_else(|| syn::Error::new(Span::call_site(), "missing `name: \"...\"`"))?;
        let tag =
            tag.ok_or_else(|| syn::Error::new(Span::call_site(), "missing `tag: SomeTag`"))?;
        let items = items
            .ok_or_else(|| syn::Error::new(Span::call_site(), "missing `components: [ ... ]`"))?;

        if items.is_empty() {
            return Err(syn::Error::new(
                Span::call_site(),
                "`components` must contain at least one transfer config",
            ));
        }

        let name = name_lit.value();
        let name_camel = name.to_upper_camel_case();
        let name_snake = name.to_snake_case();

        let module_ident = format_ident!("{}_composed_export", name_snake);
        let exporter_ident = format_ident!("{}EntityExporter", name_camel);
        let spawner_ident = format_ident!("{}EntitySpawner", name_camel);
        let plugin_ident = format_ident!("{}EntityExportPlugin", name_camel);
        let system_ident = format_ident!("export_{}_entity_changes", name_snake);
        let exporter_accessor_ident = format_ident!("{}ExporterAccessor", name_camel);
        let exporter_accessor_impl_ident = format_ident!("{}ExporterAccessorImpl", name_camel);

        let mut required: Vec<ComponentSpec> = Vec::new();
        let mut optional: Vec<ComponentSpec> = Vec::new();
        let mut all: Vec<ComponentSpec> = Vec::new();
        let mut seen_fields: HashSet<String> = HashSet::new();

        for item in items {
            let is_optional = is_option_type(&item);
            let cfg_ty = strip_option(&item);
            let field_ident = feature_field_ident_from_cfg(&cfg_ty);

            let field_key = field_ident.to_string();
            if !seen_fields.insert(field_key.clone()) {
                return Err(syn::Error::new(
                    field_ident.span(),
                    format!("duplicate component field name `{field_key}` in `components`"),
                ));
            }

            let binding_ident = format_ident!("{}_data", field_ident);
            let state_alias_ident =
                format_ident!("{}{}StateNode", name_camel, field_key.to_upper_camel_case());
            let state_store_var_ident = format_ident!("{}_state_store", field_ident);
            let state_store_bind_ident = format_ident!("{}_state_store_bind", field_ident);

            let component = ComponentSpec {
                cfg_ty,
                binding_ident,
                state_alias_ident,
                state_store_var_ident,
                state_store_bind_ident,
            };

            if is_optional {
                optional.push(component.clone());
            } else {
                required.push(component.clone());
            }

            all.push(component);
        }

        Ok(Self {
            tag,
            module_ident,
            exporter_ident,
            spawner_ident,
            plugin_ident,
            system_ident,
            exporter_accessor_ident,
            exporter_accessor_impl_ident,
            required,
            optional,
            all,
        })
    }
}

fn is_option_type(ty: &Type) -> bool {
    if let Type::Path(tp) = ty {
        if let Some(seg) = tp.path.segments.last() {
            return seg.ident == "Option";
        }
    }

    false
}

fn strip_option(ty: &Type) -> Type {
    if let Type::Path(tp) = ty {
        if let Some(seg) = tp.path.segments.last() {
            if seg.ident == "Option" {
                if let syn::PathArguments::AngleBracketed(ab) = &seg.arguments {
                    if let Some(syn::GenericArgument::Type(inner)) = ab.args.first() {
                        return inner.clone();
                    }
                }
            }
        }
    }

    ty.clone()
}

fn feature_field_ident_from_cfg(cfg_ty: &Type) -> Ident {
    let raw = quote!(#cfg_ty).to_string();

    let base = raw
        .trim()
        .split("::")
        .last()
        .unwrap_or(raw.trim())
        .to_string();

    let base = base
        .strip_suffix("TransferConfig")
        .unwrap_or(&base)
        .to_string();

    let base = base
        .strip_suffix("ExportConfig")
        .unwrap_or(&base)
        .to_string();

    format_ident!("{}", base.to_snake_case())
}

pub fn expand(input: TokenStream) -> TokenStream {
    let spec = parse_macro_input!(input as Spec);

    let tag_ty = &spec.tag;
    let module_ident = &spec.module_ident;
    let exporter_ident = &spec.exporter_ident;
    let spawner_ident = &spec.spawner_ident;
    let plugin_ident = &spec.plugin_ident;
    let system_ident = &spec.system_ident;
    let exporter_accessor_ident = &spec.exporter_accessor_ident;
    let exporter_accessor_impl_ident = &spec.exporter_accessor_impl_ident;
    let optional_removed_readers_ident = format_ident!("{}OptionalRemovedReaders", exporter_ident);

    let req_cfg_tys: Vec<Type> = spec.required.iter().map(|c| c.cfg_ty.clone()).collect();
    let opt_cfg_tys: Vec<Type> = spec.optional.iter().map(|c| c.cfg_ty.clone()).collect();
    let all_cfg_tys: Vec<Type> = spec.all.iter().map(|c| c.cfg_ty.clone()).collect();

    let req_bindings: Vec<Ident> = spec
        .required
        .iter()
        .map(|c| c.binding_ident.clone())
        .collect();
    let opt_bindings: Vec<Ident> = spec
        .optional
        .iter()
        .map(|c| c.binding_ident.clone())
        .collect();

    let state_alias_idents: Vec<Ident> = spec
        .all
        .iter()
        .map(|c| c.state_alias_ident.clone())
        .collect();
    let req_data_types: Vec<TokenStream2> = req_cfg_tys
        .iter()
        .map(|cfg| quote! { <#cfg as DataTransferConfig>::DataType })
        .collect();
    let opt_data_types: Vec<TokenStream2> = opt_cfg_tys
        .iter()
        .map(|cfg| quote! { <#cfg as DataTransferConfig>::DataType })
        .collect();

    let snapshot_types: Vec<TokenStream2> = req_data_types
        .iter()
        .map(|ty| quote! { Ref<#ty> })
        .chain(opt_data_types.iter().map(|ty| quote! { Option<Ref<#ty>> }))
        .collect();

    let changed_terms: Vec<TokenStream2> = spec
        .all
        .iter()
        .map(|component| {
            let cfg = &component.cfg_ty;
            quote! { Changed<<#cfg as DataTransferConfig>::DataType> }
        })
        .collect();

    let updated_filter = if changed_terms.len() == 1 {
        let only = &changed_terms[0];
        quote! { (With::<#tag_ty>, #only) }
    } else {
        quote! { (With::<#tag_ty>, Or<( #( #changed_terms ),* )>) }
    };

    let opt_removed_reader_idents: Vec<Ident> = spec
        .optional
        .iter()
        .map(|component| format_ident!("{}_removed", component.binding_ident))
        .collect();

    let any_opt_removed_expr = if opt_removed_reader_idents.is_empty() {
        quote! { false }
    } else {
        quote! { false #( || !optional_removed_readers.#opt_removed_reader_idents.is_empty() )* }
    };

    let optional_removed_readers_definition = if opt_removed_reader_idents.is_empty() {
        quote! {}
    } else {
        quote! {
            #[derive(SystemParam)]
            struct #optional_removed_readers_ident<'w, 's> {
                #( #opt_removed_reader_idents: RemovedComponents<'w, 's, <#opt_cfg_tys as DataTransferConfig>::DataType>, )*
            }
        }
    };

    let optional_removed_readers_param = if opt_removed_reader_idents.is_empty() {
        quote! {}
    } else {
        quote! { mut optional_removed_readers: #optional_removed_readers_ident, }
    };

    let req_apply_blocks: Vec<TokenStream2> = spec
        .required
        .iter()
        .map(|component| {
            let cfg_ty = &component.cfg_ty;
            let binding = &component.binding_ident;
            let state_store_bind = &component.state_store_bind_ident;

            quote! {
                if is_created || #binding.is_changed() {
                    let did_change = #state_store_bind
                        .upsert_from_data::<#cfg_ty>(eid_i64, &*#binding, &mut identity, next_revision);
                    if did_change {
                        changed_candidate = true;
                    }
                }
            }
        })
        .collect();

    let opt_apply_blocks: Vec<TokenStream2> = spec
        .optional
        .iter()
        .map(|component| {
            let cfg_ty = &component.cfg_ty;
            let binding = &component.binding_ident;
            let state_store_bind = &component.state_store_bind_ident;
            let changed_flag = format_ident!("{}_changed", binding);

            quote! {
                let #changed_flag = #binding
                    .as_ref()
                    .map(|value| value.is_changed())
                    .unwrap_or(false);

                if is_created || #changed_flag || (#binding.is_none() && #state_store_bind.queued_implements(eid_i64)) {
                    if let Some(value) = #binding.as_ref() {
                        let did_change = #state_store_bind
                            .upsert_from_data::<#cfg_ty>(eid_i64, &*value, &mut identity, next_revision);
                        if did_change {
                            changed_candidate = true;
                        }
                    } else if !is_created {
                        if #state_store_bind.queued_implements(eid_i64) {
                            measure_export(ExportStage::Removal, || #state_store_bind.remove_optional(eid_i64, next_revision));
                            changed_candidate = true;
                        }
                    }
                }
            }
        })
        .collect();

    let state_store_resolve_blocks: Vec<TokenStream2> = spec
        .all
        .iter()
        .map(|component| {
            let state_store = &component.state_store_var_ident;
            let state_alias = &component.state_alias_ident;

            quote! {
                let mut #state_store = measure_export(ExportStage::Resolve, || #state_alias::resolve(state_store_owner.clone())).unwrap_or_else(|| {
                    panic!(
                        "{} failed to resolve {} singleton store before export tick",
                        stringify!(#exporter_ident),
                        stringify!(#state_alias)
                    )
                });
            }
        })
        .collect();

    let state_store_entity_bind_blocks: Vec<TokenStream2> = spec
        .all
        .iter()
        .map(|component| {
            let state_store = &component.state_store_var_ident;
            let state_store_bind = &component.state_store_bind_ident;

            quote! {
                let mut #state_store_bind = measure_export(ExportStage::StoreBind, || #state_store.bind_mut());
            }
        })
        .collect();

    let state_remove_blocks: Vec<TokenStream2> = spec
        .all
        .iter()
        .map(|component| {
            let state_store = &component.state_store_var_ident;

            quote! {
                measure_export(ExportStage::Removal, || #state_store.bind_mut().remove_entity(entity_id));
            }
        })
        .collect();

    let opt_removed_apply_blocks: Vec<TokenStream2> = opt_removed_reader_idents
        .iter()
        .map(|removed_reader| {
            quote! {
                for entity in query_iter(optional_removed_readers.#removed_reader.read()) {
                    // Revisit the full optional set so simultaneous removals are not lost.
                    process_entity(entity, false);
                }
            }
        })
        .collect();
    // Benchmark counters and removal tests opt in; ordinary builds omit the API and its work.
    let test_update_notice =
        cfg!(feature = "bridge-test-api").then(|| quote! { Updated(i64, i64), });
    let test_update_signal = cfg!(feature = "bridge-test-api").then(|| {
        quote! {
            #[signal]
            fn on_updated(entity_id: i64, revision: i64);
        }
    });
    let test_update_delivery = cfg!(feature = "bridge-test-api").then(|| quote! {
        EntityNotice::Updated(id, revision) => {
            if exporter.published_id_set.contains(&id) { exporter.signals().on_updated().emit(id, revision); }
        },
    });
    let test_update_listeners = cfg!(feature = "bridge-test-api").then(|| quote! {
        let report_updates = !exporter.base().get_signal_connection_list("on_updated").is_empty();
    });
    let test_update_enqueue = cfg!(feature = "bridge-test-api").then(|| quote! {
        else if report_updates {
            measure_export(ExportStage::Signal, || exporter.enqueue_notice(EntityNotice::Updated(eid_i64, next_revision)));
        }
    });
    let expanded = quote! {
        pub mod #module_ident {
            use super::*;
            use bevy::ecs::system::SystemParam;
            use bevy::prelude::*;
            use bevy_godot4::prelude::*;
            use bevy_godot4::export::profiling::{ExportProfile, Stage as ExportStage, measure as measure_export, query_iter};
            use godot::prelude::*;
            use godot::classes::Engine;
            use std::collections::{HashMap, HashSet, VecDeque};
            use std::marker::PhantomData;

            #[allow(dead_code)]
            fn __export_composed_requires_export_config() {
                fn assert_cfg<C>()
                where
                    C: ExportConfig,
                {
                }

                #( assert_cfg::<#all_cfg_tys>(); )*
            }

            #( pub type #state_alias_idents = <#all_cfg_tys as ExportConfig>::StateNode; )*
            #optional_removed_readers_definition
            use std::cell::RefCell;
            use std::rc::Rc;
            use bevy_godot4::prelude::{ExportPublication, ExportQueue, UpdateDispatcher};
            enum EntityNotice { Created(i64, i64), #test_update_notice Removed(i64) }

            #[derive(GodotClass)]
            #[class(base=Node)]
            pub struct #exporter_ident {
                revision_cache: HashMap<i64, i64>,
                published_id_set: HashSet<i64>,
                outgoing: Rc<RefCell<ExportQueue<EntityNotice>>>,
                registration: Option<Rc<ExportPublication>>,
                #[base] base: Base<Node>,
            }

            #[godot_api]
            impl #exporter_ident {
                #[signal]
                fn on_created(entity_id: i64, revision: i64);

                #test_update_signal

                #[signal]
                fn on_removed(entity_id: i64);

                #[func]
                fn resolve(owner: Gd<Node>) -> Option<Gd<#exporter_ident>> {
                    if !owner.is_instance_valid() {
                        return None;
                    }

                    let Ok(app) = BevyApp::resolve(&owner) else {
                        return None;
                    };

                    app.try_get_node_as::<#exporter_ident>(stringify!(#exporter_ident))
                }

                fn enqueue_notice(&self, notice: EntityNotice) {
                    self.outgoing.borrow_mut().push(notice);
                    if let Some(registration) = &self.registration { registration.request(); }
                }
                fn cleanup_entity(&mut self, entity_id: i64) {
                    self.revision_cache.remove(&entity_id);
                }

                /// Count the published entities without copying their IDs.
                #[func]
                fn get_known_entity_count(&self) -> i64 {
                    self.published_id_set.len() as i64
                }

                #[func]
                fn get_known_entity_ids(&self) -> PackedInt64Array {
                    let mut out = PackedInt64Array::new();
                    for entity_id in &self.published_id_set {
                        out.push(*entity_id);
                    }
                    out
                }
            }

            #[godot_api]
            impl INode for #exporter_ident {
                fn ready(&mut self) {
                    if Engine::singleton().is_editor_hint() { return; }
                    let mut delivery = UpdateDispatcher::resolve(&self.base().clone()).expect("exporter needs authored delivery");
                    let outgoing = Rc::downgrade(&self.outgoing);
                    let node_id = self.base().instance_id();
                    self.registration = Some(delivery.bind_mut().register_publication(true, move || {
                        let Some(outgoing) = outgoing.upgrade() else { return; };
                        let notice_list: Vec<_> = outgoing.borrow_mut().drain().collect();
                        // Commit state before scene creation; release the queue before callbacks.
                        for notice in notice_list {
                            let Ok(mut exporter) = Gd::<#exporter_ident>::try_from_instance_id(node_id) else { break; };
                            let mut exporter = exporter.bind_mut();
                            match notice {
                                EntityNotice::Created(id, revision) => {
                                    if !exporter.revision_cache.contains_key(&id) { continue; }
                                    exporter.published_id_set.insert(id);
                                    exporter.signals().on_created().emit(id, revision);
                                }
                                #test_update_delivery
                                EntityNotice::Removed(id) => {
                                    if exporter.published_id_set.remove(&id) { exporter.signals().on_removed().emit(id); }
                                }
                            }
                        }
                    }));
                }
                fn exit_tree(&mut self) {
                    self.registration = None;
                    self.revision_cache.clear();
                    self.published_id_set.clear();
                    self.outgoing.borrow_mut().drain().for_each(drop);
                    self.base_mut().request_ready();
                }
                fn init(base: Base<Node>) -> Self {
                    Self {
                        revision_cache: HashMap::new(),
                        published_id_set: HashSet::new(),
                        outgoing: Rc::new(RefCell::new(ExportQueue::default())),
                        registration: None,
                        base,
                    }
                }
            }

            #[derive(GodotClass)]
            #[class(base=Node)]
            pub struct #spawner_ident {
                #[export]
                #[var]
                scene: Option<Gd<PackedScene>>,
                #[export]
                #[var]
                parent_path: NodePath,
                #[export]
                #[var]
                prepared_reserve: i32,
                reserve: PreparedViewReserve,
                initial_preparation: bool,
                performance_scope: u64,
                pending_creations: VecDeque<(u64, i64, i64)>,
                spawned_roots: HashMap<i64, Gd<Node>>,
                entity_meta_cache: HashMap<i64, Gd<EntityMeta>>,
                entity_registry: Option<Gd<EntityRegistry>>,
                parent_node_cache: Option<Gd<Node>>,
                exported_group_cache: Option<Gd<Node>>,
                #[base] base: Base<Node>,
            }

            #[godot_api]
            impl #spawner_ident {
                #[signal]
                fn on_spawned(entity_id: i64, revision: i64);

                #[signal]
                fn on_despawned(entity_id: i64);

                #[func]
                fn resolve(owner: Gd<Node>) -> Option<Gd<#spawner_ident>> {
                    if !owner.is_instance_valid() {
                        return None;
                    }

                    let Ok(app) = BevyApp::resolve(&owner) else {
                        return None;
                    };

                    app.try_get_node_as::<#spawner_ident>(stringify!(#spawner_ident))
                }

                fn ensure_child_root(parent: &mut Gd<Node>, child_name: &str) -> Gd<Node> {
                    if let Some(existing) = parent.try_get_node_as::<Node>(child_name) {
                        return existing;
                    }

                    let mut node = Node::new_alloc();
                    node.set_name(child_name);
                    parent.add_child(&node);
                    node
                }

                fn parent_node(&mut self) -> Option<Gd<Node>> {
                    if let Some(parent) = self.parent_node_cache.as_ref() {
                        if parent.is_instance_valid() {
                            if !self.parent_path.is_empty() {
                                return Some(parent.clone());
                            }

                            if let Some(group) = self.exported_group_cache.as_ref() {
                                if group.is_instance_valid() {
                                    return Some(group.clone());
                                }

                                godot_error!(
                                    "{} exported grouping node became invalid after initial resolve",
                                    stringify!(#spawner_ident)
                                );
                                return None;
                            }

                            let mut host = parent.clone();
                            let group = Self::ensure_child_root(&mut host, "Exported");
                            self.exported_group_cache = Some(group.clone());
                            return Some(group);
                        }

                        godot_error!(
                            "{} parent node became invalid after initial resolve",
                            stringify!(#spawner_ident)
                        );
                        return None;
                    }

                    godot_error!(
                        "{} parent node was not resolved during ready()",
                        stringify!(#spawner_ident)
                    );
                    None
                }

                fn resolve_entity_meta_from_root(&mut self, entity_id: i64) -> Option<Gd<EntityMeta>> {
                    let Some(root) = self.spawned_roots.get(&entity_id).cloned() else {
                        self.entity_meta_cache.remove(&entity_id);
                        return None;
                    };

                    if !root.is_instance_valid() {
                        self.spawned_roots.remove(&entity_id);
                        self.entity_meta_cache.remove(&entity_id);
                        return None;
                    }

                    let Some(meta) = EntityMeta::resolve_from_scene_root(root.clone(), entity_id) else {
                        return None;
                    };
                    self.entity_meta_cache.insert(entity_id, meta.clone());
                    Some(meta)
                }

                fn ensure_spawned_entity_meta(&mut self, entity_id: i64) -> Option<Gd<EntityMeta>> {
                    if let Some(cached) = self.entity_meta_cache.get(&entity_id) {
                        if cached.is_instance_valid() {
                            return Some(cached.clone());
                        }
                    }

                    if let Some(meta) = self.resolve_entity_meta_from_root(entity_id) {
                        return Some(meta);
                    }

                    if self.prepared_reserve > 0 {
                        return self.activate_prepared_view(entity_id);
                    }

                    let Some(scene) = self.scene.as_ref() else {
                        return None;
                    };

                    if !scene.is_instance_valid() {
                        panic!("{} scene is invalid; set a valid `scene` on spawner", stringify!(#spawner_ident));
                    }

                    let Some(instance) = measure_work(
                        concat!(stringify!(#spawner_ident), ": instantiate scene"),
                        || scene.instantiate(),
                    ) else {
                        panic!("Failed to instantiate scene for {}", stringify!(#spawner_ident));
                    };

                    let Some(mut meta) = EntityMeta::resolve_from_scene_root(instance.clone(), entity_id) else {
                        return None;
                    };
                    meta.bind_mut().assign_entity_id(entity_id);

                    let Some(mut parent) = self.parent_node() else {
                        return None;
                    };
                    measure_work(concat!(stringify!(#spawner_ident), ": attach scene"), || {
                        parent.add_child(&instance);
                    });
                    self.spawned_roots.insert(entity_id, instance.clone());

                    self.register_entity_meta(entity_id, meta.clone());

                    self.entity_meta_cache.insert(entity_id, meta.clone());
                    Some(meta)
                }

                fn prepare_view(&mut self) -> Option<PreparedViewSlot> {
                    let scene = self.scene.as_ref()?.clone();
                    let mut parent = self.parent_node()?;
                    measure_work(concat!(stringify!(#spawner_ident), ": prepare view"), || {
                        PreparedViewReserve::prepare(&scene, &mut parent)
                    })
                }

                fn activate_prepared_view(&mut self, entity_id: i64) -> Option<Gd<EntityMeta>> {
                    let slot = match self.reserve.take() {
                        Some(view) => view,
                        None => measure_work(concat!(stringify!(#spawner_ident), ": reserve miss"), || {
                            self.prepare_view()
                        })?,
                    };
                    let PreparedViewSlot { mut view, identity: mut meta } = slot;
                    measure_work(concat!(stringify!(#spawner_ident), ": activate view"), || {
                        meta.bind_mut().assign_entity_id(entity_id);
                        self.register_entity_meta(entity_id, meta.clone());
                        PreparedViewReserve::activate(&mut view, &meta);
                    });
                    self.spawned_roots.insert(entity_id, view.upcast());
                    self.entity_meta_cache.insert(entity_id, meta.clone());
                    Some(meta)
                }

                fn register_entity_meta(&mut self, entity_id: i64, meta: Gd<EntityMeta>) {
                    let Some(mut registry) = self.entity_registry.as_ref().cloned() else {
                        godot_error!(
                            "{} cannot register entity {}: EntityRegistry was not resolved during ready()",
                            stringify!(#spawner_ident),
                            entity_id
                        );
                        return;
                    };

                    if !registry.is_instance_valid() {
                        godot_error!(
                            "{} cannot register entity {}: cached EntityRegistry became invalid",
                            stringify!(#spawner_ident),
                            entity_id
                        );
                        return;
                    }

                    registry.bind_mut().register_entity_meta(entity_id, meta);
                }

                fn unregister_entity_meta(&mut self, entity_id: i64) {
                    let Some(mut registry) = self.entity_registry.as_ref().cloned() else {
                        return;
                    };

                    if !registry.is_instance_valid() {
                        return;
                    }

                    registry.bind_mut().unregister_entity_meta(entity_id);
                }

                fn cleanup_entity(&mut self, entity_id: i64) {
                    let mut custom_cleanup = false;
                    let meta = self.entity_meta_cache.remove(&entity_id);

                    if let Some(mut meta) = meta.as_ref().cloned() {
                        if meta.is_instance_valid() {
                            custom_cleanup = meta.bind().is_custom_cleanup_enabled();
                            meta.bind_mut().cancel_updates();
                            meta.signals().on_despawning().emit(entity_id);
                        }
                    }

                    self.unregister_entity_meta(entity_id);

                    if let Some(root) = self.spawned_roots.remove(&entity_id) {
                        if !root.is_instance_valid() {
                            return;
                        }
                        // A view that owns its destruction must finish it before leaving.
                        if !custom_cleanup && self.prepared_reserve > 0 {
                            if let (Ok(mut view), Some(meta)) = (root.clone().try_cast::<PreparedEntityView>(), meta) {
                                let keep_view = self.reserve.available() < self.prepared_reserve as usize;
                                measure_work(concat!(stringify!(#spawner_ident), ": release view"), || {
                                    PreparedViewReserve::release(&mut view, meta);
                                    if keep_view {
                                        self.reserve.park(view);
                                    }
                                });
                                if keep_view {
                                    return;
                                }
                            }
                        }
                        if !custom_cleanup {
                            let mut root = root;
                            root.queue_free();
                        }
                    }
                }

                #[func]
                fn get_prepared_view_count(&self) -> i32 {
                    self.reserve.available() as i32
                }

                #[func]
                fn get_spawned_entity_ids(&self) -> PackedInt64Array {
                    let mut out = PackedInt64Array::new();
                    for entity_id in self.spawned_roots.keys() {
                        out.push(*entity_id);
                    }
                    out
                }

                #[func]
                fn _on_created(&mut self, entity_id: i64, revision: i64) {
                    // The game has already created the entity. Its view can enter on the next frame.
                    self.pending_creations
                        .push_back((Engine::singleton().get_process_frames(), entity_id, revision));
                    self.base_mut().set_process(true);
                }

                #[func]
                fn _on_removed(&mut self, entity_id: i64) {
                    // An entity that vanishes before its view is ready has nothing to remove.
                    self.pending_creations.retain(|&(_, id, _)| id != entity_id);
                    if !self.spawned_roots.contains_key(&entity_id) {
                        return;
                    }
                    self.cleanup_entity(entity_id);
                    self.signals().on_despawned().emit(entity_id);
                }
            }

            #[godot_api]
            impl INode for #spawner_ident {
                fn init(base: Base<Node>) -> Self {
                    Self {
                        scene: None,
                        parent_path: NodePath::default(),
                        prepared_reserve: 0,
                        reserve: PreparedViewReserve::default(),
                        initial_preparation: true,
                        performance_scope: 0,
                        pending_creations: VecDeque::new(),
                        spawned_roots: HashMap::new(),
                        entity_meta_cache: HashMap::new(),
                        entity_registry: None,
                        parent_node_cache: None,
                        exported_group_cache: None,
                        base,
                    }
                }

                fn ready(&mut self) {
                    self.initial_preparation = true;
                    let prepare = self.prepared_reserve > 0;
                    self.base_mut().set_process(prepare);
                    let host = self.base().clone().upcast::<Node>();
                    let Ok(mut owner) = BevyApp::resolve(&host) else {
                        panic!("{} failed to connect: BevyApp node is missing", stringify!(#spawner_ident));
                    };
                    let Some(mut exporter) = owner.try_get_node_as::<#exporter_ident>(stringify!(#exporter_ident)) else {
                        panic!("{} failed to connect: {} node is missing", stringify!(#spawner_ident), stringify!(#exporter_ident));
                    };
                    // Consume the previous frame's requests before Bevy starts this frame's work.
                    self.base_mut().set_process_priority(owner.get_process_priority().saturating_sub(1));
                    self.performance_scope = owner.bind().performance_scope_id();

                    let owner_node: Gd<Node> = owner.clone().upcast();
                    self.entity_registry = EntityRegistry::resolve(&owner_node);
                    if self.entity_registry.is_none() {
                        godot_error!(
                            "{} failed to resolve EntityRegistry under BevyApp; spawned entities will not be registered",
                            stringify!(#spawner_ident)
                        );
                    }

                    if !self.parent_path.is_empty() {
                        self.parent_node_cache = Some(self.base().get_node_as::<Node>(&self.parent_path));
                    } else {
                        self.parent_node_cache = Some(owner.bind().resolve_node_host());
                    }

                    let created = Callable::from_object_method(&self.to_gd(), "_on_created");
                    if !exporter.is_connected("on_created", &created) {
                        exporter.connect("on_created", &created);
                    }



                    let removed = Callable::from_object_method(&self.to_gd(), "_on_removed");
                    if !exporter.is_connected("on_removed", &removed) {
                        exporter.connect("on_removed", &removed);
                    }
                }

                fn process(&mut self, _delta: f64) {
                    let _scope = enter_app_scope(self.performance_scope);
                    let frame = Engine::singleton().get_process_frames();
                    let target = self.prepared_reserve.max(0) as usize;
                    let preparing_level = self.initial_preparation;
                    let mut activated = false;
                    while let Some(&(published_frame, entity_id, revision)) = self.pending_creations.front() {
                        if published_frame >= frame {
                            break;
                        }
                        self.pending_creations.pop_front();
                        if self.ensure_spawned_entity_meta(entity_id).is_some() {
                            self.signals().on_spawned().emit(entity_id, revision);
                            activated = true;
                        }
                    }
                    // Prepare the initial reserve during level setup. Later, spread new views
                    // over quiet frames and leave room for views returned by deaths.
                    let ready_target = if preparing_level { target } else { target.div_ceil(2) };
                    if !activated && self.pending_creations.is_empty() {
                        let missing = ready_target.saturating_sub(self.reserve.available());
                        let to_prepare = if preparing_level { missing } else { missing.min(1) };
                        for _ in 0..to_prepare {
                            let Some(view) = self.prepare_view() else {
                                godot_error!("{} needs a PreparedEntityView scene for its reserve", stringify!(#spawner_ident));
                                self.base_mut().set_process(false);
                                return;
                            };
                            self.reserve.put(view);
                        }
                        self.initial_preparation = false;
                    }
                    if self.pending_creations.is_empty() && self.reserve.available() >= ready_target {
                        self.base_mut().set_process(false);
                    }
                }

                fn exit_tree(&mut self) {
                    self.pending_creations.clear();
                    self.reserve.clear();
                }
            }

            #[derive(Debug, Default)]
            struct #exporter_accessor_impl_ident {
                node: Option<Gd<#exporter_ident>>,
                had_report_missing: bool,
                had_report_invalid: bool,
            }

            #[derive(SystemParam)]
            struct #exporter_accessor_ident<'w, 's> {
                gd: NonSendMut<'w, #exporter_accessor_impl_ident>,
                phantom: PhantomData<&'s ()>,
            }

            impl #exporter_accessor_ident<'_, '_> {
                fn get(&mut self, app: &mut BevyAppSubsystem) -> Option<Gd<#exporter_ident>> {
                    if let Some(cached) = self.gd.node.as_ref() {
                        if cached.is_instance_valid() {
                            return Some(cached.clone());
                        }

                        if !self.gd.had_report_invalid {
                            godot_error!(
                                "{} accessor: cached exporter became invalid after initial resolve",
                                stringify!(#exporter_ident)
                            );
                            self.gd.had_report_invalid = true;
                        }
                        return None;
                    }

                    if self.gd.had_report_missing {
                        return None;
                    }

                    let host = app.host_node();

                    let Some(exporter) = host.try_get_node_as::<#exporter_ident>(stringify!(#exporter_ident)) else {
                        self.gd.node = None;
                        self.gd.had_report_missing = true;
                        godot_error!(
                            "{} accessor: failed initial resolve under BevyApp host",
                            stringify!(#exporter_ident)
                        );
                        return None;
                    };

                    self.gd.node = Some(exporter.clone());
                    Some(exporter)
                }
            }

            #[allow(non_snake_case)]
            fn #system_ident(
                created: Query<Entity, Added<#tag_ty>>,
                updated: Query<Entity, #updated_filter>,
                mut removed: RemovedComponents<#tag_ty>,
                #optional_removed_readers_param
                snapshot: Query<( #( #snapshot_types, )* ), With<#tag_ty>>,
                mut identity: IdentitySubsystem,
                mut app: BevyAppSubsystem,
                mut exporter_accessor: #exporter_accessor_ident,
            ) {
                // Observe the original query flow without buffering or reordering entities.
                let _profile = ExportProfile::begin(stringify!(#system_ident));
                let (any_created, any_updated, any_removed, any_opt_removed) = measure_export(ExportStage::Query, || {
                    (!created.is_empty(), !updated.is_empty(), !removed.is_empty(), #any_opt_removed_expr)
                });

                if !any_created && !any_updated && !any_removed && !any_opt_removed {
                    return;
                }

                let Some(mut exporter) = measure_export(ExportStage::Resolve, || exporter_accessor.get(&mut app)) else {
                    return;
                };
                let mut exporter = measure_export(ExportStage::StoreBind, || exporter.bind_mut());
                let state_store_owner: Gd<Node> = measure_export(ExportStage::Resolve, || app.host_node());
                #( #state_store_resolve_blocks )*

                let mut created_bits: HashSet<u64> = HashSet::new();

                if any_created {
                    for entity in query_iter(created.iter()) {
                        measure_export(ExportStage::Deduplicate, || created_bits.insert(entity.to_bits()));
                    }
                }

                let mut emitted_entity_ids: HashSet<i64> = HashSet::new();

                #test_update_listeners
                let mut process_entity = |entity: Entity, is_created: bool| {
                    // Removal readers can also contain already-despawned entities.
                    // Check the live snapshot before allocating or recovering an ID.
                    let Ok(( #( #req_bindings, )* #( #opt_bindings, )* )) = measure_export(ExportStage::Snapshot, || snapshot.get(entity)) else {
                        return;
                    };
                    let eid_i64 = measure_export(ExportStage::Snapshot, || identity.get_identity(entity));
                    if emitted_entity_ids.contains(&eid_i64) { return; }

                    let next_revision = measure_export(ExportStage::Bookkeeping, || exporter.revision_cache.get(&eid_i64).copied().unwrap_or(-1) + 1);
                    let mut changed_candidate = false;

                    {
                        #( #state_store_entity_bind_blocks )*
                        #( #req_apply_blocks )*
                        #( #opt_apply_blocks )*
                    }

                    if is_created || changed_candidate {
                        measure_export(ExportStage::Bookkeeping, || exporter.revision_cache.insert(eid_i64, next_revision));
                        measure_export(ExportStage::Deduplicate, || emitted_entity_ids.insert(eid_i64));

                        if is_created {
                            measure_export(ExportStage::Signal, || exporter.enqueue_notice(EntityNotice::Created(eid_i64, next_revision)));
                        } #test_update_enqueue
                    }
                };

                if any_created {
                    for entity in query_iter(created.iter()) {
                        process_entity(entity, true);
                    }
                }

                if any_updated {
                    for entity in query_iter(updated.iter()) {
                        if measure_export(ExportStage::Deduplicate, || created_bits.contains(&entity.to_bits())) {
                            continue;
                        }

                        process_entity(entity, false);
                    }
                }

                #( #opt_removed_apply_blocks )*

                if any_removed {
                    for entity in query_iter(removed.read()) {
                        if let Some(entity_id) = measure_export(ExportStage::Snapshot, || identity.try_get_identity(entity)) {
                            #( #state_remove_blocks )*
                            measure_export(ExportStage::Removal, || exporter.cleanup_entity(entity_id));
                            measure_export(ExportStage::Signal, || exporter.enqueue_notice(EntityNotice::Removed(entity_id)));
                        }
                    }
                }


            }

            pub struct #plugin_ident;

            impl Plugin for #plugin_ident {
                fn build(&self, app: &mut App) {
                    app.init_non_send_resource::<#exporter_accessor_impl_ident>();
                    app.add_systems(PostUpdate, #system_ident);
                }
            }
        }

        pub use #module_ident::{
            #exporter_ident,
            #spawner_ident,
            #plugin_ident,
            #( #state_alias_idents, )*
        };
    };

    expanded.into()
}
