# Liston

<p align="center"><img src="assets/logo.png" alt="Liston logo" width="240"></p>

Liston gives coding agents precise context instead of whole files. It parses a project with Tree-sitter, keeps a graph of declarations and references in a local SQLite file, and answers questions about it over MCP. It is written in Haskell, runs on your machine and sends nothing anywhere.

Liston is based on the ideas of [surgical-context-mcp](https://github.com/erayerturk/surgical-context-mcp) by Eray Erturk and keeps its eleven tool names. It is a separate implementation in Haskell, with more languages and without Godot support.

## Quick start

You need [Claude Code](https://code.claude.com/docs) on Linux x86_64. Install Liston once:

```sh
curl -fsSL https://raw.githubusercontent.com/kopebax/liston-mcp/main/install.sh | sh
```

Then work as usual, in any project:

```sh
cd your-project
claude
```

There is nothing to choose or configure. Claude uses Liston when it helps; you can also ask directly:

- *What breaks if I rename `checkout`?*
- *Which tests should I run for my changes?*
- *How does `login` reach the database?*

## Tools

| Tool | Question it answers |
| --- | --- |
| `get_edit_context` | What do I need to know to change this symbol? Source, callers, dependencies, tests, within a token budget |
| `check_rename_or_delete` | What breaks if I rename or delete it? Confirmed, probable and textual references are listed separately |
| `search_symbols` | Where is it? Matches names, parts of names, documentation and paths |
| `get_symbol_impact` | What depends on it, directly and transitively? |
| `find_flow` | How does A reach B, including through events and HTTP endpoints? |
| `tests_for` | Which tests exercise it? |
| `get_diff_impact` | What does my git diff touch, and which tests should run? |
| `check_translations` | Which translation keys are missing, empty, duplicated or inconsistent? |
| `get_architecture_map` | How is this project organised? |
| `reindex_project` | Update or rebuild the index now |
| `get_token_savings` | How large were the answers compared with the files behind them? |

Symbols can be given as a name, a qualified name (`Cart.checkout`), a node ID (`shop/cart.py::Cart.checkout`) or a position (`shop/cart.py:12`). An ambiguous name is never guessed: the answer lists the candidates.

Queries refresh the index themselves. Only files whose size or modification time changed are read again.

## Languages

| | Declarations | Calls and references | Imports |
| --- | --- | --- | --- |
| TypeScript, JavaScript, TSX, JSX | ✓ | ✓ with declared and constructed types | relative, `tsconfig` paths, workspace packages, CommonJS |
| Python | ✓ | ✓ with annotations and constructors | absolute, relative, re-exports |
| Go, Rust | ✓ | ✓ with receiver and field types | `go.mod`, module tree, workspace crates |
| Java, C#, PHP | ✓ | ✓ with field, parameter and local types | packages and namespaces |
| Haskell | ✓ | ✓ by scope and import | modules |
| Bash, PowerShell, Perl | ✓ | ✓ by scope and import | sourced files and modules |
| SQL | tables, views, routines, triggers, columns | ✓ including foreign keys | – |

It also reads JSON, YAML and TOML keys, gettext `.po` files and JSON locale catalogues, HTTP routes and clients (Spring, JAX-RS, ASP.NET, Express-style routers, Flask, FastAPI, `fetch`, axios, requests, …), literal event names, environment variables, and serialized field names (Go tags, Serde, Jackson, Gson, System.Text.Json, Pydantic aliases).

Every link carries its evidence:

| Confidence | Meaning |
| --- | --- |
| Exact | Lexical scope, an import binding or the enclosing type |
| Scoped | A declared type or the same package |
| NameOnly | The only declaration with that name; shown as *probable* |
| Heuristic | Not linked |

This is static analysis. Reflection, dependency injection by string, generated code and other repositories are invisible to it, so an empty result is never proof that code is unused.

## Installation details

The script downloads one self-contained program to `~/.local/bin`, checks its checksum and runs `liston-mcp install`, which adds a user-wide Claude Code plugin with the MCP server and a hook. Claude Code then starts Liston with every session, Liston finds the project and indexes it in the background, and it exits with the session.

- **Update:** run the install command again.
- **Remove:** `liston-mcp uninstall`, then delete `~/.local/bin/liston-mcp`.

### Which project

The enclosing git repository of the directory where `claude` was started, or that directory itself. Repositories are indexed at startup, other directories only when a tool is used. Your home directory is never indexed.

### What the plugin does

- **Read:** in an indexed project, reading a source file of more than 300 lines as a whole is declined, with an outline of its declarations. Reads with a `limit` of up to 300 lines pass.
- **Grep:** when the pattern is the name of an indexed symbol, its location is added as a hint. The search still runs.
- **Liston's own tools** run without a permission prompt in the current project. For any other directory Claude Code asks as usual.

If anything goes wrong the hook stays silent and the tool call proceeds.

### Other MCP clients

Register the command `liston-mcp`, or `liston-mcp --root /path/to/project` if the client does not start it in the project directory. It speaks MCP on standard input and output.

### Build from source

You need GHC 9.6 or newer, Cabal 3.10 or newer, and a C compiler. The first build compiles fifteen grammars and takes several minutes.

```sh
git clone --recurse-submodules --shallow-submodules https://github.com/kopebax/liston-mcp.git
cd liston-mcp
cabal update
cabal install exe:liston-mcp
liston-mcp install
```

## Files in your project

Liston creates `.liston/` with `graph.sqlite` and `usage-telemetry.tsv`. The directory ignores itself in git and can be deleted at any time. Liston follows `.gitignore`, and `.listonignore` in the same syntax can exclude more. Dependency and build directories, nested repositories, symbolic links, minified bundles and lock files are always skipped, as are source files over 1.5 MB and data files over 1 MB.

## Development

```sh
cabal build all --enable-tests
cabal test all --enable-tests
test/e2e.sh "$(cabal list-bin liston-mcp)"   # the real program, including Claude Code if installed
```

`scripts/build-release.sh` builds the archive that `install.sh` downloads, in Docker; `./install.sh release/liston-mcp-linux-x86_64.tar.gz` installs it locally.

[docs/ARCHITECTURE.md](docs/ARCHITECTURE.md) explains how the parts fit together, [ROADMAP.md](ROADMAP.md) lists the project rules and what is missing.

## License

[MIT](LICENSE). The grammars in `vendor/` keep their own licenses.
