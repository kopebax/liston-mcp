-- | One small project per language, checked from source text to stored edges.
module LanguageSpec (languageTests) where

import Data.Text (Text)
import qualified Data.Text as T
import Fixtures
import Harness
import Liston.Core.Types

src :: [Text] -> Text
src = T.unlines

languageTests :: [Test]
languageTests = group "languages"
  [ expectations "TypeScript"
      [ ("src/service.ts", src
          [ "import { Repo as Store } from './repo';", "import type { User } from './types';", "import axios from 'axios';", ""
          , "/** Loads users. */", "export class UserService extends Base implements Loader {", "  private store: Store;"
          , "  constructor(private audit: Audit) { super(); }"
          , "  async load(id: string): Promise<User> {", "    this.check(id);", "    const user = await this.store.find(id);", "    axios.get('/x');", "    format(user);", "    return user;", "  }"
          , "  private check(id: string): void { if (!id) throw new Error('id'); }", "}"
          , "class Base {}", "interface Loader { load(id: string): unknown }"
          , "export const format = (u: User) => u.name;" ])
      , ("src/repo.ts", src ["export class Repo {", "  find(id: string) { return query(id); }", "}", "function query(id: string) { return id; }"])
      , ("src/types.ts", src ["export interface User { name: string }"])
      , ("src/index.ts", src ["export * from './service';", "export { Repo } from './repo';"])
      , ("src/app.tsx", src ["import { UserService, Repo } from '.';", "export default function App() {", "  const service = new UserService(null);", "  service.load('1');", "  const repo = new Repo();", "  return repo.find('2');", "}"])
      , ("src/other.ts", src ["export function find() { return 1; }", "export function shadow(format: () => void) { format(); }"])
      , ("src/main.ts", src ["import Root from './app';", "Root();"]) ]
      [ Has "src/service.ts::UserService" ClassSymbol
      , Doc "src/service.ts::UserService" "Loads users."
      , Span "src/service.ts::UserService" 6 17
      , Signature "src/service.ts::UserService.load" "async load(id: string): Promise<User>"
      , Edge "src/service.ts::UserService" Inherits "src/service.ts::Base" Exact
      , Edge "src/service.ts::UserService" Implements "src/service.ts::Loader" Exact
      , Edge "src/service.ts::UserService" Contains "src/service.ts::UserService.load" Exact
      , Edge "src/service.ts::UserService.load" Calls "src/service.ts::UserService.check" Exact
      , Edge "src/service.ts::UserService.load" Calls "src/repo.ts::Repo.find" Scoped
      , Edge "src/service.ts::UserService.load" Calls "src/service.ts::format" Exact
      , Edge "src/service.ts::UserService.load" ReferencesObject "src/types.ts::User" Exact
      , Outside "src/service.ts::UserService.load" "get"
      , Edge "src/service.ts::module" Imports "src/repo.ts::Repo" Exact
      , Edge "src/repo.ts::Repo.find" Calls "src/repo.ts::query" Exact
      , Edge "src/app.tsx::App" Calls "src/service.ts::UserService" Exact
      , Edge "src/app.tsx::App" Calls "src/service.ts::UserService.load" Scoped
      , Edge "src/app.tsx::App" Calls "src/repo.ts::Repo.find" Scoped
      , Edge "src/main.ts::module" Calls "src/app.tsx::App" Exact
      , NoLink "src/other.ts::shadow" "src/service.ts::format" ]
  , expectations "TypeScript path aliases and workspaces"
      [ ("tsconfig.base.json", "{ // shared\n \"compilerOptions\": {\"baseUrl\": \".\", \"paths\": {\"@shared/*\": [\"shared/*\"],}}}")
      , ("packages/app/tsconfig.json", "{\"extends\": \"../../tsconfig.base.json\"}")
      , ("packages/app/src/a.ts", "import { Thing } from '@shared/models';\nimport { tool } from '@acme/kit';\nimport { deep } from '@acme/kit/extra';\nexport function use() { tool(); deep(); return new Thing(); }\n")
      , ("shared/models.ts", "export class Thing {}\n")
      , ("packages/kit/package.json", "{\"name\": \"@acme/kit\", \"exports\": {\".\": \"./dist/index.js\", \"./*\": \"./dist/*.js\"}}")
      , ("packages/kit/src/index.ts", "export function tool() {}\n"), ("packages/kit/src/extra.ts", "export function deep() {}\n") ]
      [ Edge "packages/app/src/a.ts::use" Calls "shared/models.ts::Thing" Exact
      , Edge "packages/app/src/a.ts::use" Calls "packages/kit/src/index.ts::tool" Exact
      , Edge "packages/app/src/a.ts::use" Calls "packages/kit/src/extra.ts::deep" Exact ]
  , expectations "JavaScript"
      [ ("lib/store.js", src ["class Store { get(key) { return helper(key); } }", "function helper(k) { return k; }", "exports.build = function () { return new Store(); };", "module.exports.Store = Store;"])
      , ("lib/use.js", src ["const { Store, build: make } = require('./store');", "const ns = require('./store');", "function run() {", "  make();", "  ns.build();", "  const s = new Store();", "  s.get('a');", "  [1].map(x => x);", "}", "const api = { start() { run(); }, stop: () => run() };"]) ]
      [ Edge "lib/use.js::run" Calls "lib/store.js::build" Exact
      , Edge "lib/use.js::run" Calls "lib/store.js::Store" Exact
      , Edge "lib/use.js::run" Calls "lib/store.js::Store.get" Scoped
      , Edge "lib/store.js::Store.get" Calls "lib/store.js::helper" Exact
      , Edge "lib/use.js::start" Calls "lib/use.js::run" Exact
      , Edge "lib/use.js::stop" Calls "lib/use.js::run" Exact ]
  , expectations "Python"
      [ ("pkg/__init__.py", "from .core import Engine\n")
      , ("pkg/core.py", src
          [ "\"\"\"Core module.\"\"\"", "import os", "from . import util", "from .util import clean as tidy", ""
          , "class Engine(Base):", "    \"\"\"Runs jobs.\"\"\"", "    def __init__(self, store: \"Store\"):", "        self.store = Store()", "        self.name = 'x'", ""
          , "    def run(self, job):", "        self.prepare(job)", "        self.store.save(job)", "        util.check(job)", "        tidy(job)", "        os.getenv('MODE')", "        print(job)", ""
          , "class Base:", "    def prepare(self, job):", "        pass", "", "class Store:", "    def save(self, item): pass" ])
      , ("pkg/util.py", src ["def check(x):", "    return x", "", "def clean(x):", "    return check(x)", "", "def print_all(): pass"])
      , ("main.py", src ["from pkg import Engine", "import pkg.util", "", "@decorated", "def main():", "    engine = Engine(None)", "    engine.run(1)", "    pkg.util.check(1)"]) ]
      [ Doc "pkg/core.py::Engine" "Runs jobs.", Doc "pkg/core.py::module" "Core module."
      , Signature "pkg/core.py::Engine.run" "def run(self, job):"
      , Has "pkg/core.py::Engine.store" FieldSymbol
      , Edge "pkg/core.py::Engine" Inherits "pkg/core.py::Base" Exact
      , Edge "pkg/core.py::Engine.run" Calls "pkg/core.py::Base.prepare" Exact
      , Edge "pkg/core.py::Engine.run" Calls "pkg/core.py::Store.save" Scoped
      , Edge "pkg/core.py::Engine.run" Calls "pkg/util.py::check" Exact
      , Edge "pkg/core.py::Engine.run" Calls "pkg/util.py::clean" Exact
      , Tagged "pkg/core.py::Engine.run" "environment" "MODE"
      , Outside "pkg/core.py::Engine.run" "print"
      , Edge "main.py::main" Calls "pkg/core.py::Engine" Exact
      , Edge "main.py::main" Calls "pkg/core.py::Engine.run" Scoped
      , Edge "main.py::main" Calls "pkg/util.py::check" Exact
      , Span "main.py::main" 4 8 ]
  , expectations "Go"
      [ ("go.mod", "module example.com/app\n\ngo 1.22\n")
      , ("main.go", src ["package main", "", "import (", "\t\"fmt\"", "\tst \"example.com/app/store\"", ")", "", "func main() {", "\ts := st.NewStore()", "\ts.Save(\"x\")", "\tfmt.Println(st.Version)", "\trun()", "}"])
      , ("run.go", "package main\n\nfunc run() {}\n")
      , ("store/store.go", src ["package store", "", "// Store keeps things.", "type Store struct {", "\tlog Logger", "\tName string `json:\"name,omitempty\"`", "}", "", "const Version = \"1\"", "", "func NewStore() *Store { return &Store{} }", "", "func (s *Store) Save(v string) {", "\ts.log.Write(v)", "\ts.flush()", "}"])
      , ("store/log.go", src ["package store", "", "type Logger struct{}", "", "func (l Logger) Write(v string) {}", "", "func (s *Store) flush() {}"]) ]
      [ Has "store/store.go::Store" StructSymbol, Doc "store/store.go::Store" "Store keeps things."
      , Edge "main.go::main" Calls "store/store.go::NewStore" Exact
      , Edge "main.go::main" Calls "store/store.go::Store.Save" Scoped
      , Edge "main.go::main" Calls "run.go::run" Scoped
      , Outside "main.go::main" "Println"
      , Edge "store/store.go::Store.Save" Calls "store/log.go::Logger.Write" Scoped
      , Edge "store/store.go::Store.Save" Calls "store/log.go::Store.flush" Scoped
      , Tagged "store/store.go::Store.Name" "wire" "name" ]
  , expectations "Rust"
      [ ("Cargo.toml", "[package]\nname = \"my-app\"\n")
      , ("src/main.rs", src ["mod store;", "mod util;", "use crate::store::{Store, Save as Persist};", "use util::clean;", "", "fn main() {", "    let s = Store::new();", "    s.save(1);", "    clean();", "    crate::util::deep::dig();", "    println!(\"{}\", clean());", "}"])
      , ("src/store.rs", src ["use serde::Serialize;", "/// Keeps things.", "#[derive(Serialize)]", "#[serde(rename_all = \"camelCase\")]", "pub struct Store {", "    pub user_id: u32,", "    #[serde(rename = \"n\")]", "    pub name: String,", "}", "pub trait Save { fn save(&self, v: u32); }", "impl Store {", "    pub fn new() -> Self { Store { user_id: 1, name: String::new() } }", "    fn check(&self) {}", "}", "impl Save for Store {", "    fn save(&self, v: u32) { self.check(); }", "}"])
      , ("src/util/mod.rs", "pub mod deep;\npub fn clean() {}\n"), ("src/util/deep.rs", "pub fn dig() { super::clean(); }\n") ]
      [ Doc "src/store.rs::Store" "Keeps things.", Span "src/store.rs::Store" 3 9
      , Edge "src/main.rs::main" Calls "src/store.rs::Store.new" Exact
      , Edge "src/main.rs::main" Calls "src/store.rs::Store.save" Scoped
      , Edge "src/main.rs::main" Calls "src/util/mod.rs::clean" Exact
      , Edge "src/main.rs::main" Calls "src/util/deep.rs::dig" Exact
      , Edge "src/util/deep.rs::dig" Calls "src/util/mod.rs::clean" Exact
      , Edge "src/store.rs::Store" Implements "src/store.rs::Save" Exact
      , Edge "src/store.rs::Store.save" Calls "src/store.rs::Store.check" Exact
      , Tagged "src/store.rs::Store.user_id" "wire" "userId", Tagged "src/store.rs::Store.name" "wire" "n" ]
  , expectations "Java"
      [ ("src/a/Service.java", src ["package a;", "import b.Repo;", "import static b.Util.clean;", "/** Serves. */", "public class Service extends Base implements Api {", "  private final Repo repo;", "  public Service(Repo repo) { this.repo = repo; }", "  @Override", "  public void run(String id) {", "    repo.save(id);", "    this.repo.save(id);", "    helper();", "    clean(id);", "    local();", "    Worker w = new Worker();", "    w.work();", "    System.out.println(id);", "  }", "  private void local() {}", "}"])
      , ("src/a/Base.java", "package a;\nclass Base { protected void helper() {} }\n"), ("src/a/Api.java", "package a;\ninterface Api { void run(String id); }\n"), ("src/a/Worker.java", "package a;\nclass Worker { void work() {} }\n")
      , ("src/b/Repo.java", "package b;\npublic class Repo {\n  @JsonProperty(\"repo_id\") private String id;\n  public void save(String id) {}\n}\n"), ("src/b/Util.java", "package b;\npublic class Util { public static void clean(String s) {} }\n") ]
      [ Doc "src/a/Service.java::Service" "Serves."
      , Edge "src/a/Service.java::Service" Inherits "src/a/Base.java::Base" Scoped
      , Edge "src/a/Service.java::Service" Implements "src/a/Api.java::Api" Scoped
      , Edge "src/a/Service.java::Service.run" Calls "src/b/Repo.java::Repo.save" Scoped
      , Edge "src/a/Service.java::Service.run" Calls "src/a/Base.java::Base.helper" Exact
      , Edge "src/a/Service.java::Service.run" Calls "src/a/Service.java::Service.local" Exact
      , Edge "src/a/Service.java::Service.run" Calls "src/b/Util.java::Util.clean" Exact
      , Edge "src/a/Service.java::Service.run" Calls "src/a/Worker.java::Worker.work" Scoped
      , Outside "src/a/Service.java::Service.run" "println"
      , Tagged "src/b/Repo.java::Repo.id" "wire" "repo_id" ]
  , expectations "C#"
      [ ("A/Service.cs", src ["using App.Data;", "namespace App.Core;", "/// <summary>Serves.</summary>", "public class Service : Base, IService {", "  private readonly Repo _repo;", "  public Service(Repo repo) { _repo = repo; }", "  public async Task Run(int id) {", "    _repo.Save(id);", "    Helper();", "    var w = new Worker();", "    w.Work();", "    Console.WriteLine(id);", "  }", "  [JsonPropertyName(\"full_name\")] public string Name { get; set; }", "}"])
      , ("A/Base.cs", "namespace App.Core { public class Base { protected void Helper() {} } public interface IService { Task Run(int id); } class Worker { public void Work() {} } }\n")
      , ("B/Repo.cs", "namespace App.Data { public class Repo { public void Save(int id) {} } }\n") ]
      [ Doc "A/Service.cs::Service" "Serves."
      , Edge "A/Service.cs::Service" Inherits "A/Base.cs::Base" Scoped
      , Edge "A/Service.cs::Service" Implements "A/Base.cs::IService" Scoped
      , Edge "A/Service.cs::Service.Run" Calls "B/Repo.cs::Repo.Save" Scoped
      , Edge "A/Service.cs::Service.Run" Calls "A/Base.cs::Base.Helper" Exact
      , Edge "A/Service.cs::Service.Run" Calls "A/Base.cs::Worker.Work" Scoped
      , Tagged "A/Service.cs::Service.Name" "wire" "full_name" ]
  , expectations "PHP"
      [ ("src/Service.php", src ["<?php", "namespace App\\Core;", "use App\\Data\\Repo as Store;", "use App\\Data;", "/** Serves. */", "class Service extends Base implements Api {", "  use Logs;", "  public function __construct(private Store $store) {}", "  public function run(Job $job): void {", "    $this->store->save($job);", "    $this->helper();", "    $this->log();", "    Store::make();", "    $x = new Data\\Repo();", "    $x->save(1);", "    \\App\\Core\\tool();", "    tool();", "    getenv('MODE');", "    Clock::now();", "  }", "}"])
      , ("lib/Clock.php", "<?php\nclass Clock { public static function now() {} }\n")
      , ("tests/stubs/Clock.php", "<?php\nclass Clock { public static function now() {} }\n")
      , ("src/Base.php", "<?php\nnamespace App\\Core;\nabstract class Base { protected function helper() {} }\ninterface Api {}\ntrait Logs { function log() {} }\nfunction tool() {}\nclass Job {}\n")
      , ("src/Data/Repo.php", "<?php\nnamespace App\\Data;\nclass Repo { public function save($x) {} public static function make() {} }\n") ]
      [ Doc "src/Service.php::Service" "Serves."
      , Edge "src/Service.php::Service" Inherits "src/Base.php::Base" Scoped
      , Edge "src/Service.php::Service" Inherits "src/Base.php::Logs" Scoped
      , Edge "src/Service.php::Service.run" Calls "src/Data/Repo.php::Repo.save" Scoped
      , Edge "src/Service.php::Service.run" Calls "src/Base.php::Base.helper" Exact
      , Edge "src/Service.php::Service.run" Calls "src/Base.php::Logs.log" Exact
      , Edge "src/Service.php::Service.run" Calls "src/Data/Repo.php::Repo.make" Exact
      , Edge "src/Service.php::Service.run" Calls "lib/Clock.php::Clock.now" NameOnly
      , Edge "src/Service.php::Service.run" Calls "src/Base.php::tool" Scoped
      , Edge "src/Service.php::Service.run" ReferencesObject "src/Base.php::Job" Scoped
      , Tagged "src/Service.php::Service.run" "environment" "MODE" ]
  , expectations "Bash"
      [ ("bin/run.sh", src ["#!/bin/bash", "DIR=$(dirname \"$0\")", "source \"$DIR/../lib/util.sh\"", "# Starts it.", "start() {", "  log hi", "  x=$(value)", "  grep a b", "}", "start"])
      , ("lib/util.sh", "log() { echo \"$1\"; }\nvalue() { log x; }\n") ]
      [ Doc "bin/run.sh::start" "Starts it."
      , Edge "bin/run.sh::module" Imports "lib/util.sh::module" Exact
      , Edge "bin/run.sh::start" Calls "lib/util.sh::log" Exact
      , Edge "bin/run.sh::start" Calls "lib/util.sh::value" Exact
      , Edge "bin/run.sh::module" Calls "bin/run.sh::start" Exact
      , Outside "bin/run.sh::start" "grep" ]
  , expectations "PowerShell"
      [ ("run.ps1", src [". ./lib/util.ps1", "# Starts it.", "function Start-It {", "  param([string]$Name)", "  $r = Get-Value 1", "  Write-Log -Text $Name", "}", "class Box {", "  [string]$Label", "  [void] Open([int]$a) { $this.Close() }", "  [void] Close() { }", "}", "Start-It"])
      , ("lib/util.ps1", src ["function Write-Log {", "  param($Text)", "  Write-Host $Text", "}", "function Get-Value {", "  param($n)", "  return $n", "}"]) ]
      [ Has "run.ps1::Start-It" FunctionSymbol, Doc "run.ps1::Start-It" "Starts it."
      , Edge "run.ps1::Start-It" Calls "lib/util.ps1::Write-Log" Exact
      , Edge "run.ps1::Start-It" Calls "lib/util.ps1::Get-Value" Exact
      , Edge "run.ps1::Box.Open" Calls "run.ps1::Box.Close" Exact
      , Edge "run.ps1::module" Calls "run.ps1::Start-It" Exact ]
  , expectations "SQL"
      [ ("db/schema.sql", src ["CREATE TABLE app.orgs (id INT PRIMARY KEY);", "CREATE TABLE app.users (id INT PRIMARY KEY, org_id INT REFERENCES app.orgs(id));", "CREATE VIEW active AS SELECT u.id FROM app.users u WHERE score(u.id) > 1;", "CREATE FUNCTION score(a INT) RETURNS INT AS $$ SELECT 1 FROM orgs $$ LANGUAGE sql;"]) ]
      [ Has "db/schema.sql::users" TableSymbol, Has "db/schema.sql::users.org_id" ColumnSymbol
      , Edge "db/schema.sql::users.org_id" ForeignKey "db/schema.sql::orgs" Exact
      , Edge "db/schema.sql::active" ReferencesObject "db/schema.sql::users" Exact
      , Edge "db/schema.sql::active" Calls "db/schema.sql::score" Exact
      , Edge "db/schema.sql::score" ReferencesObject "db/schema.sql::orgs" Exact ]
  , expectations "Haskell"
      [ ("src/App/Main.hs", src ["module App.Main (main) where", "import qualified App.Util as U", "import App.Types (Shape(..), area)", "", "-- | Entry point.", "main :: IO ()", "main = do", "  print (U.clean 1)", "  let total = area (Circle 2)", "  helper total", "", "helper :: Int -> IO ()", "helper 0 = pure ()", "helper n = print n"])
      , ("src/App/Util.hs", "module App.Util where\nclean :: Int -> Int\nclean x = x + 1\n")
      , ("src/App/Types.hs", src ["module App.Types where", "data Shape = Circle Int | Square { side :: Int } deriving Show", "class HasArea a where", "  area :: a -> Int", "instance HasArea Shape where", "  area (Circle r) = r", "  area (Square s) = s"]) ]
      [ Doc "src/App/Main.hs::main" "Entry point.", Signature "src/App/Main.hs::main" "main :: IO ()"
      , Span "src/App/Main.hs::helper" 12 14
      , HasNot "src/App/Main.hs::helper~2"
      , Edge "src/App/Main.hs::main" Calls "src/App/Util.hs::clean" Exact
      , Edge "src/App/Main.hs::main" Calls "src/App/Main.hs::helper" Exact
      , Edge "src/App/Main.hs::main" Calls "src/App/Types.hs::HasArea.area" Exact
      , Has "src/App/Types.hs::Shape" TypeSymbol
      , Outside "src/App/Main.hs::main" "print" ]
  , expectations "Perl"
      [ ("run.pl", src ["use strict;", "use My::Store qw(open_store);", "# Starts it.", "sub start {", "  my $s = open_store();", "  My::Store::log_it(1);", "  helper(2);", "}", "sub helper { return 1; }", "start();"])
      , ("lib/My/Store.pm", src ["package My::Store;", "use parent 'My::Base';", "sub open_store { my ($self) = @_; $self->check; return 1; }", "sub check { 1 }", "sub log_it { 1 }", "1;"]) ]
      [ Has "lib/My/Store.pm::My::Store" PackageSymbol, Doc "run.pl::start" "Starts it."
      , Edge "run.pl::start" Calls "lib/My/Store.pm::My::Store::open_store" Exact
      , Edge "run.pl::start" Calls "lib/My/Store.pm::My::Store::log_it" Exact
      , Edge "run.pl::start" Calls "run.pl::helper" Exact
      , Edge "lib/My/Store.pm::My::Store::open_store" Calls "lib/My/Store.pm::My::Store::check" Exact ]
  , expectations "ambiguous names are not linked"
      [ ("a.sh", "deploy() { :; }\n"), ("b.sh", "deploy() { :; }\n"), ("c.sh", "deploy\n"), ("d.sh", "only_one() { :; }\n"), ("e.sh", "only_one\n") ]
      [ Outside "c.sh::module" "deploy", Edge "e.sh::module" Calls "d.sh::only_one" NameOnly ]
  , expectations "HTTP endpoints"
      [ ("api/UserController.java", src ["package api;", "@RestController", "@RequestMapping(\"/api/users\")", "public class UserController {", "  @GetMapping(\"/{id}\")", "  public String get(String id) { return id; }", "}"])
      , ("api/server.js", "app.post('/api/items/:id', auth, saveItem);\nfunction saveItem() {}\n")
      , ("api/app.py", "@app.get(\"/health\")\ndef health(): pass\n\n@app.route(\"/multi\", methods=[\"POST\"])\ndef multi(): pass\n")
      , ("api/Ctl.cs", "[Route(\"api/[controller]\")]\npublic class OrdersController { [HttpGet(\"{id}\")] public int Get(int id) { return id; } }\n")
      , ("web/client.ts", "export async function loadUser(id: string) { return fetch(`${BASE}/api/users/${id}?x=1`); }\nexport const save = () => fetch('/api/items/3', { method: 'POST' });\n") ]
      [ Tagged "api/UserController.java::UserController.get" "api:server" "GET /api/users/{}"
      , Tagged "api/server.js::module" "api:server" "POST /api/items/{}"
      , Tagged "api/app.py::health" "api:server" "GET /health", Tagged "api/app.py::multi" "api:server" "POST /multi"
      , Tagged "api/Ctl.cs::OrdersController.Get" "api:server" "GET /api/orders/{}"
      , Tagged "web/client.ts::loadUser" "api:client" "GET /api/users/{}"
      , Tagged "web/client.ts::save" "api:client" "POST /api/items/3" ]
  , expectations "syntax errors do not hide the rest of a file"
      [ ("broken.py", "def good():\n    helper()\n\ndef bad(:\n    pass\n\ndef helper():\n    pass\n") ]
      [ Edge "broken.py::good" Calls "broken.py::helper" Exact ]
  ]
