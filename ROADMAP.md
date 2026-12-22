# Roadmap

## Rules

- The eleven public tools keep their names and arguments. Improve them; do not add others.
- It has to work without choices or settings: install once, then start `claude`. MCP over standard input and output only; no server to manage, no ports, no separate analysis CLI.
- Haskell. No Godot, GDScript or `.tscn`.
- The SQLite schema stays at version 1.
- Link only on evidence. An ambiguous name stays unresolved.

## Known limits

- Types come from annotations, constructors and declared fields. Return types are not inferred, so in `makeCart().checkout()` the call is matched by name at best.
- Overloads share one name; calls link to the first.
- Go interfaces are satisfied implicitly, so implementations are not linked to them.
- YAML and TOML are read line by line: keys inside flow collections are not indexed.
- Events are matched by literal name across the whole project; constants used as event names are not followed.
- `check_translations` recognises common function names such as `t`, `_` and `gettext`, not custom wrappers.
- Haskell `where` and `let` bindings belong to their enclosing function.
- Every session keeps its own graph in memory; for a project with thousands of files that is several hundred megabytes.

## Next

1. Return types of functions and methods as receiver evidence.
2. Vue and Svelte single-file components, HTML templates.
3. Protocol Buffers and GraphQL as contracts between services.
4. Request and response models on HTTP endpoints.
5. Release programs for macOS, ARM and Windows.
