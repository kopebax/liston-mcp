# Architecture

```text
scan ──> parse ──> extract ──> resolve ──> SQLite + graph in memory ──> tools ──> MCP over stdio
        (per changed file)  (whole project)
```

| Module | Responsibility |
| --- | --- |
| `Liston.Index.Scanner` | Finds files, applies ignore rules, detects changes by size and time, then by hash |
| `Liston.Parser.TreeSitter`, `cbits/` | Copies a Tree-sitter tree into an immutable Haskell value in one FFI call |
| `Liston.Extract.*` | One pass over the tree of one file: declarations, references, imports, endpoints, wire names, data keys |
| `Liston.Index.Resolver` | Decides which declaration each reference means |
| `Liston.Index.ProjectConfig` | `tsconfig.json`, `package.json`, `go.mod`, `Cargo.toml` |
| `Liston.Index.Service` | Orchestrates an update, one lock and one cached graph per project |
| `Liston.Storage.SQLite` | Schema, loading and saving; no logic |
| `Liston.Query.*` | One module per question, pure functions over `Graph` where possible |
| `Liston.MCP.*` | Tool schemas, argument checks, JSON-RPC |
| `Liston.Index.Project` | Which project a directory belongs to |
| `Liston.Runtime.*` | Command line and the stdio server; it indexes at startup and answers requests side by side |
| `Liston.Hooks.*` | Claude Code hook, and the plugin that registers server and hook |

## Extraction is local, resolution is global

Extraction sees a single file and never guesses about others. A reference is stored as the name that was written plus its *receiver*: nothing for a bare name, `self`, `super`, `self.field`, `type:T` for a value whose type is written down or constructed, a dotted path, or `?` when nothing is known. Imports are stored as edges whose receiver is `local|original`.

The resolver is a pure function of all nodes, all edges and the build manifests. It runs over the whole project whenever anything changed and writes back only the links that differ. It works in memory on several threads, and it is what makes an incremental update equal to a full rebuild: a file that did not change can still gain or lose a link when its target moves.

The order for a bare name is: enclosing scopes, the file, explicit imports, wildcard imports, the package. A name imported from outside the project is never linked. Only after that, and only in languages where a name can be visible without an import, may a unique name match be recorded as `NameOnly`.

## Graph

Node IDs are `path::Qualified.name`, with `~2`, `~3`… for overloads. They contain no line numbers, so they survive unrelated edits.

`Liston.Query.Graph` adds links that no single reference states: publisher to subscriber of the same event, client to handler of the same endpoint, interface method to its implementations. They are derived when the graph is loaded and are not stored.

## Storage

`.liston/graph.sqlite`, schema version 1: `files`, `nodes`, `edges`, `locale_messages`, `locale_issues`, `metadata`. `metadata.extractor_version` forces a rebuild when extraction changes; bump `extractorVersion` in `Liston.Extract` together with such a change. `metadata.generation` changes with every write, so a session notices when another process has updated the index and stops trusting its graph in memory.

## Adding a language

1. Add the grammar as a submodule and its C files to `liston-mcp.cabal`.
2. Add a constructor to `Lang` in `Liston.Parser.TreeSitter`.
3. Describe its declarations in `Liston.Extract.Code`, its imports in `Liston.Extract.Imports`, and import lookup in `Liston.Index.Resolver`.
4. Add a fixture project to `test/LanguageSpec.hs`.
