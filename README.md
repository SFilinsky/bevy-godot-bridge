# Bevy Godot Bridge

This library lets a Godot scene run Bevy simulation, interact with it, and get updates reactively.

It is experimental and actively developed.

The library is published so other people can learn from the idea and follow the direction, not because the API is
stable. Backwards compatibility is not a goal yet. If a cleaner architecture requires changing public API, generated
nodes, or scene contracts, the cleaner architecture wins.

It was forked from [bevy_godot4](https://github.com/jrockett6/bevy_godot4), but the concept has changed substantially.

## Try overlapping gameplay with presentation

Leave `BEVY_FRAME_MODE` unset for normal sequential updates. To compare the
same game with one update in flight, choose a profile that inserts
`FrameOverlap` before installing event exporters. Set the environment variable
before launching Godot. Other profiles ignore it.

| Mode | What happens after the scene has started |
| --- | --- |
| `sequential` | Finish Bevy and deliver changes in the current display frame. |
| `inline` | Deliver the preceding update and run all calculations on the host. This isolates the cost of the new timing. |
| `parallel` | Deliver the preceding update while a worker computes fixed gameplay. |

The bridge starts one update per active process call. The regular Bevy clock
decides how many gameplay ticks are due. Startup, empty updates and catch-up
with multiple ticks stay on the host. For one tick, the host accepts input
and the worker runs `FixedUpdate`. The next update waits for the result if
necessary. A host query that needs the world sooner can also force a wait.
An input may be visible one display frame later. A slow worker never causes
the bridge to skip a tick or repeat a command.

Only enable this for one-world profiles with the standard Bevy main loop.
Check custom schedules and changes to the loop order first. Keep scene calls,
node handles, message delivery and debug drawing on the host. A worker may
only touch data safe to use on that thread. An event must capture values
while the source exists, including its identity. The captured snapshot must
be safe to share across threads. The scene drains completed events and
action replies without borrowing the running world. Use `enqueue_input`
for runtime commands. Use the existing published values for display.

For an occasional read that needs the world, such as a selected route,
use `BevyApp::read_when_ready`. It reads immediately when no tick awaits
publication. Otherwise the host reads after finishing that tick, even
if another caller already collected the worker. Return owned values
and defer any callback until the app borrow ends. Discard a reply if
its selection changed. A raw world query can wait for gameplay and see
a result before the corresponding scene update.

Set `BEVY_FRAME_TRACE=1` for individual split ticks. `issued` and `presented`
are process frame numbers. `update` counts requests since activation.
`fixed_us` is elapsed simulation time. The remaining fields with a
`_us` suffix measure microseconds on the host clock. `wake_us` measures
submission to worker start, `work_us` covers gameplay and `spare_us` tells
how early the result was ready. Each missed handoff names the requester
and records its wait even with tracing off. Check the `bridge_frames`
summary at shutdown for unmatched updates, waits and inline fallbacks.

A separate option, `FixedEntityExports`, skips unchanged entity scans
between ticks. Insert it before installing entity exporters only when all
changes and removals are visible at startup or on an update with a fixed
tick. Keep the default for profiles that can change entities on other
frames. Replies and individual events are always independent of that choice.

## Versions

Build with Rust 1.97.1 and Bevy 0.20.1. The bridge uses godot-rust 0.5.6 with
the Godot 4.7 interface. Run the example with Godot 4.8.

## Documentation

Bridge contracts should be documented in the bridge itself: code comments, module docs, this README, or docs under
`bevy-godot-docs/`. Public macros, traits, and Godot nodes should explain what they do and when to use them.

### Recording frequent timing samples

A game with hundreds of measured systems can spend longer building a report
than running the code it measures. For a live table sorted for display, use
`PerformanceMetrics.get_metrics()`. For a recorder, call `capture_counters()`
once per sample on the main thread. Hand the returned table to the writer
and treat it as read-only. Each index identifies one row across these columns.

| Column | Meaning |
| --- | --- |
| `names` | Row names in discovery order |
| `kinds` | 1 for a system, 2 for a schedule that groups systems, 0 to skip |
| `calls`, `total_ms` | Number of calls and accumulated milliseconds |
| `a1`, `a5`, `a30` | Smoothed milliseconds per call over 1, 5 and 30 seconds |

Use the names and kinds from the same sample. A new app can have the same
row count and a different order. A row can change kind. Avoid adding a
schedule to the systems it already includes. To verify a reader, capture
both formats before the next update, match by name and compare calls,
averages and totals. Check the first read separately because it copies names.

For exporters, see [when to reuse store references](src/scene/node_registry/README.md#reusing-store-references-during-export).

### Startup Initialization Contract

`BevyApp` owns the Bevy update loop. It waits for Godot scene initialization before the first Bevy update.

`InitializationCoordinator` owns the Godot-side startup pass:

1. Initializer nodes register themselves from their own `_ready()` callbacks.
2. The coordinator groups registered nodes by initialization phase.
3. `PreImport` initializers create any initializer nodes that must exist first.
4. Configuration initializers run next. This includes action static data and other settings-like imports.
5. Entity initializers run after that. This includes level-authored entity imports and their component imports.
6. Within each phase, initializers run in scene-tree order.
7. Initializers send startup data to `BevyApp`.
8. The coordinator marks `BevyApp` as scene-initialized.
9. On the next `BevyApp.process()`, queued imports are read and the first Bevy update runs.

This guarantees scene-authored imports are sent before gameplay systems can observe the Bevy world. The coordinator
must not call the Bevy update loop directly because initializer methods may need to find and change `BevyApp` while
submitting their data.

If a startup node affects how entities are spawned, it should use the configuration phase. If a startup node creates or
configures scene-authored entities, it should use the entity phase.

Scenes that do not include an `InitializationCoordinator` keep standalone behavior: `BevyApp` starts after its own
setup finishes, and any registered initializer node calls `initialize()` immediately with a one-time warning. Add a
coordinator when the scene has Godot-authored startup data that must be ordered before the first Bevy update or grouped
across multiple initialization phases.

### App profiles

An app profile is a typed Godot node that chooses one fixed Bevy setup. Select the profile node in the Godot editor;
there are no profile strings or runtime switches.

The profile owns only setup. Its `BevyApp` child remains the one app node that every other bridge node finds through
the existing `BevyApp::resolve()` path. Godot scripts do not need to know which profile is active.

Define each setup in its own Rust file:

```rust
use bevy::prelude::App;
use bevy_godot4::prelude::bevy_app_profiles;

pub fn configure_gameplay(app: &mut App) {
    app.add_plugins(GameplayPlugin);
}
```

List profiles once in their parent module. This macro creates the one Godot
entry point required by the library.

```rust
bevy_app_profiles! {
    GameplayBevyApp => gameplay::configure_gameplay,
    BenchmarkBevyApp => benchmark::configure,
}
```

Then author the profile and its app in a scene. The typed `bevy_app` property is visible in the Inspector.

```text
GameplayBevyApp
└── BevyApp
    └── UpdateDispatcher (UpdateDispatcher)
```

Assign the delivery child to BevyApp's `update_dispatcher` property; it delivers scene updates after Bevy finishes.

## The Concept

The original idea was that Bevy could manipulate Godot scenes and drive the whole game. Rust's multithreaded resource
rules made that difficult: Godot objects had to be passed around as `NonSend` Bevy resources. It also meant the Godot
Editor lost much of its value when Bevy created everything at runtime.

The new concept focuses on what Bevy and Godot each do well.

### Bevy breakdown

Advantages:

- modular gameplay architecture
- a large ecosystem of plugins and tools that Rust code can use
- potential for better performance than GDScript, depending on the implementation

Disadvantages:

- weak UI and rendering tools
- without an editor and artist workflow, it is difficult for non-programmers to use

### Godot breakdown

Advantages:

- an editor
- flexible scene node system
- visually editable UI
- input handling
- simple cross-platform builds
- easy entry level for non-programmers

Disadvantages:

- it lacks enough structure for large gameplay systems, so projects need custom tooling and architecture work
- GDScript has limits that normal programming languages do not

### Getting good of both worlds

They complement each other, so the bridge combines them while keeping their responsibilities separate.

Godot treats Bevy as an isolated simulation and binds to its exported state to update the scene. Godot can also read
input and send it to Bevy through clearly defined actions.

Bevy gameplay logic should not know about Godot directly. Export is configured in a separate module, so the game stays
separable from Godot.

Godot serves as the front end and host for Bevy. Bevy serves as the simulation. If Bevy is removed from a project, the
underlying simulation is gone. If Godot is removed, Bevy can keep working with a different solution for presentation
and input.

### Long-term future

If Bevy develops a solid editor that allows non-programmers to work with the engine, it could make this bridge obsolete.
With a native solution, the workflow would be more straightforward.

### Finding a scene service

Look up a Bevy app from the host node that needs it. The nearest scene root owns the lookup. Apps, coordinators and generated state stores register with Godot, which updates their group membership on tree entry and exit. A state store must be a direct child of the resolved app. Missing or duplicate providers keep their existing diagnostics.

While a scene is entering, later siblings may already be parented without appearing in a live group. The root takes a temporary snapshot of its authored app and coordinator candidates. Detached scenes and partially mounted branches use scoped discovery. Callers can keep the resolved reference for their own lifetime. Rebind when the provider or owning scope changes.
