extends SceneTree
## Run with --script THIS_FILE -- res://authored_app_profile.tscn.
## The fixture orders consumers before providers and moves them between two levels.


class EarlyConsumer extends Node:
	var expected: BevyApp
	var found_during_entry := false

	func _enter_tree() -> void:
		found_during_entry = BevyApp.resolve_or_null(self) == expected


class Initializer extends Node:
	var calls := 0

	func initialize() -> void:
		calls += 1


class MountDuringEntry extends Node:
	var profile: PackedScene
	var found := false

	func _enter_tree() -> void:
		# The level snapshot predates this newly built branch.
		var branch := Node.new()
		var consumer := EarlyConsumer.new()
		var provider := profile.instantiate()
		consumer.expected = provider.get_node("BevyApp") as BevyApp
		branch.add_child(consumer)
		branch.add_child(provider)
		add_child(branch)
		found = consumer.found_during_entry


func _initialize() -> void:
	_run.call_deferred()


func _run() -> void:
	var profile := load(OS.get_cmdline_user_args()[0]) as PackedScene
	var mounting_level := SceneRoot.new()
	var mounting := MountDuringEntry.new()
	mounting.profile = profile
	mounting_level.add_child(mounting)
	root.add_child(mounting_level)
	if not mounting.found:
		push_error("New provider mounted during level entry was missed")
		mounting_level.free()
		quit(1)
		return
	mounting_level.free()
	var outer := SceneRoot.new()
	var wrapper := Node.new()
	var consumer := EarlyConsumer.new()
	var provider := profile.instantiate()
	consumer.expected = provider.get_node("BevyApp") as BevyApp
	wrapper.add_child(consumer)
	wrapper.add_child(provider)
	outer.add_child(wrapper)
	var nested := SceneRoot.new()
	var nested_provider := profile.instantiate()
	nested.add_child(nested_provider)
	outer.add_child(nested)
	var nested_app := nested_provider.get_node("BevyApp") as BevyApp

	# Detached scenes already have all their authored children.
	var ok := BevyApp.resolve_or_null(consumer) == consumer.expected
	ok = ok and _check_root_scripts(outer, nested, consumer)
	root.add_child(outer)
	# Resolve again while both levels are live. Moving the same node must
	# make it disappear from its old level even while the node stays valid.
	var scripts := RootScripts.resolve_or_null(consumer)
	var temporary := SceneRoot.new()
	root.add_child(temporary)
	scripts.reparent(temporary)
	ok = ok and RootScripts.resolve_or_null(temporary) == scripts
	var current := RootScripts.new()
	outer.add_child(current)
	ok = ok and RootScripts.resolve_or_null(consumer) == current
	temporary.free()
	ok = ok and consumer.found_during_entry and BevyApp.resolve_or_null(nested) == nested_app
	# Warm typed lookup must see removal and later re-registration of its class.
	NodeRegistry.unregister(consumer.expected)
	ok = ok and BevyApp.resolve_or_null(consumer) == null
	NodeRegistry.register_level_singleton(consumer.expected)
	ok = ok and BevyApp.resolve_or_null(consumer) == consumer.expected

	# A mounted subtree may contain an app after an early consumer.
	var second := SceneRoot.new()
	root.add_child(second)
	wrapper.reparent(second)
	ok = ok and consumer.found_during_entry and BevyApp.resolve_or_null(second) == consumer.expected
	# Removing the outer provider leaves only a nested one. It must stay invisible here.
	var initializer := Initializer.new()
	outer.add_child(initializer)
	InitializationCoordinator.register_pre_import_initializer_node(initializer)
	ok = ok and initializer.calls == 1

	# After replacement, a duplicate is rejected, and removal restores the single result.
	root.remove_child(second)
	var other := BevyApp.new()
	second.add_child(other)
	ok = ok and BevyApp.resolve_or_null(consumer) == null
	second.remove_child(other)
	other.free()
	ok = ok and BevyApp.resolve_or_null(consumer) == consumer.expected
	outer.free()
	second.free()
	if not ok:
		push_error("Scoped service lookup failed")
		quit(1)
		return
	print("Scoped service lookup passed")
	quit()


func _check_root_scripts(outer: SceneRoot, nested: SceneRoot, consumer: Node) -> bool:
	var original := RootScripts.new()
	var other := RootScripts.new()
	outer.add_child(original)
	nested.add_child(other)
	var ok := RootScripts.resolve_or_null(consumer) == original
	ok = ok and RootScripts.resolve_or_null(nested) == other

	# Keep the old scripts alive and restore the same child count. A stale
	# lookup would still find a valid node, but it would belong to another level.
	outer.remove_child(original)
	var replacement := RootScripts.new()
	outer.add_child(replacement)
	ok = ok and RootScripts.resolve_or_null(consumer) == replacement
	var child := Node.new()
	original.add_child(child)
	ok = ok and RootScripts.resolve_or_null(child) == original
	original.free()
	return ok
