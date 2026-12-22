# Liston

<p align="center"><img src="assets/logo.png" alt="Liston logo" width="240"></p>

<p align="center">
<a href="https://github.com/kopebax/liston-mcp/actions/workflows/ci.yml"><img src="https://github.com/kopebax/liston-mcp/actions/workflows/ci.yml/badge.svg?branch=main" alt="CI"></a>
<a href="https://github.com/kopebax/liston-mcp/releases/latest"><img src="https://img.shields.io/github/v/release/kopebax/liston-mcp?label=release&amp;color=2ea44f" alt="Latest release"></a>
<a href="LICENSE"><img src="https://img.shields.io/github/license/kopebax/liston-mcp?color=blue" alt="License: MIT"></a>
<a href="#build-from-source"><img src="https://img.shields.io/badge/Haskell-GHC%209.6%2B-5e5086?logo=haskell&amp;logoColor=white" alt="Haskell, GHC 9.6 or newer"></a>
<a href="#installation-details"><img src="https://img.shields.io/badge/platform-Linux%20x86__64-555?logo=linux&amp;logoColor=white" alt="Platform: Linux x86_64"></a>
<a href="https://modelcontextprotocol.io"><img src="https://img.shields.io/badge/MCP-stdio-555?logo=modelcontextprotocol&amp;logoColor=white" alt="MCP over stdio"></a>
<a href="https://code.claude.com/docs"><img src="https://img.shields.io/badge/Claude%20Code-plugin-d97757?logo=claude&amp;logoColor=white" alt="Claude Code plugin"></a>
<a href="#languages"><img src="https://img.shields.io/badge/parser-Tree--sitter-4c9a2a" alt="Parser: Tree-sitter"></a>
</p>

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

## Numbers

### Tokens

Six questions about Liston's own source code (51 files), each answered by one tool call. *Whole files* is the size of the files behind the answer.

| Question | Tool | Answer | Whole files |
| --- | --- | ---: | ---: |
| What do I need to change `resolveEdges`? | `get_edit_context` | 645 | 11,179 |
| What breaks if I rename `clip`? | `check_rename_or_delete` | 298 | 22,803 |
| What depends on `buildGraph`? | `get_symbol_impact` | 346 | 20,814 |
| How does `serve` reach `resolveEdges`? | `find_flow` | 98 | 11,871 |
| Which tests cover `parseRule`? | `tests_for` | 86 | 3,296 |
| Where is the code about hooks? | `search_symbols` | 278 | 9,383 |
| **Total** | | **1,751** | **79,346** |

This is an upper bound on the savings: it assumes that every one of these files would otherwise be read in full, and it counts four characters as one token. Ask Claude for the *Liston token savings* to see the same table for your project.

### Speed

| Project | Files | References | First index | Question, nothing changed | Question after an edit | Peak memory |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Liston | 51 | 10,217 | 0.5 s | 0.01 s | 0.1 s | 113 MB |
| [Flask](https://github.com/pallets/flask) | 101 | 10,090 | 0.9 s | 0.04 s | 0.3 s | 113 MB |
| [Express](https://github.com/expressjs/express) | 149 | 17,199 | 0.9 s | 0.03 s | 0.1 s | 120 MB |
| [Gin](https://github.com/gin-gonic/gin) | 110 | 23,817 | 1.2 s | 0.03 s | 0.2 s | 128 MB |
| [Django](https://github.com/django/django) | 4,350 | 368,714 | 78 s | 2 s | 42 s | 756 MB |

Single runs of version 0.3.0 in December 2026 on a four-core laptop (Intel i5-11300H) that was also doing other work. Projects with thousands of files work, but are still slow.

## How it works

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="assets/how-it-works-dark.svg">
  <img src="assets/how-it-works.svg" alt="Claude Code asks Liston over MCP and gets exact context. Liston parses changed project files with Tree-sitter and keeps the graph in SQLite.">
</picture>

Liston has no port, no background service and no settings. A question such as *how does `serve` reach `resolveEdges`?* is answered with exact places instead of files:

```text
1. `serve` (src/Liston/Runtime/Server.hs:22-37)
2. calls `refresh` at src/Liston/Runtime/Server.hs:35 — defined in src/Liston/Index/Service.hs:84-94
3. calls `updateIndex` at src/Liston/Index/Service.hs:93 — defined in src/Liston/Index/Service.hs:96-174
4. calls `resolveEdges` at src/Liston/Index/Service.hs:149 — defined in src/Liston/Index/Resolver.hs:56-69
```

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

### Limits

- This is static analysis. Reflection, dependency injection by string, generated code and other repositories are invisible to it, so an empty result is never proof that code is unused.
- Links marked *probable* rest on a name alone: verify them.
- Return types are not inferred, so chained calls such as `makeCart().checkout()` are linked by name at best.
- Every session keeps its own graph in memory; see the numbers above for large projects.
- The ready-made program is for Linux x86_64 only. [ROADMAP.md](ROADMAP.md) lists what is planned.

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
