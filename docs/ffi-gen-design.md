# Compiler-driven JVM FFI binding generation

## 1. Background and Motivation

### Current state

Every JVM interop point in idris-jvm is a hand-written `%foreign` declaration: a
descriptor string plus a matching Idris type signature. For example, from
`src/Compiler/Jvm/Asm.idr`:

```idris
%foreign "jvm:.add(i:java/util/Collection java/lang/Object Bool),java/util/Collection"
prim_add : Collection a -> Object -> PrimIO Bool

%foreign "jvm:<init>(java/util/ArrayList),java/util/ArrayList"
prim_newArrayList : PrimIO ArrayList
```

Writing these by hand is tedious and fragile. The descriptor string encodes the
JVM method name, parameter types, return type, dispatch kind (static / virtual /
interface / constructor / field) and owner class — and any mismatch between the
descriptor and the real class on the classpath surfaces only at **runtime**, as a
`NoSuchMethodError` or a linkage failure, never at compile time.

### Goal

Generate these bindings automatically. The user names the JVM classes they want to
import, and the compiler produces a normal Idris module of typed `%foreign`
declarations plus idiomatic wrappers — derived from the actual bytecode on the
classpath, so the descriptors are correct by construction.

```sh
idris2 --cg jvm --jvm-ffi-import java/util/ArrayList,java/util/List Main.idr
```

```idris
-- Main.idr
import Java.Util

main : IO ()
main = do
  xs <- ArrayList.new
  _  <- ArrayList.add xs "hello"   -- String accepted where Object is expected
  n  <- List.size xs               -- ArrayList used through the List interface
  putStrLn "size = \{show n}"
```

## 2. Why not elaborator reflection?

The obvious tool is elaborator reflection (`%macro` / the `Elab` monad): inspect a
type and emit declarations at compile time. It is the **wrong** tool here, for one
decisive reason:

> **`Elab` cannot reach the JVM.** A reflection script can manipulate `TTImp`
> syntax and query the *Idris* typing context, but it has no Java reflection, no
> FFI, no way to read a `.class` file. It can only *synthesize* from metadata it is
> already handed — it cannot *discover* a class's API.

The information we need (method names, parameter/return types, static-vs-instance,
interface-vs-class) lives in JVM bytecode, and reading bytecode is I/O that `Elab`
does not have.

### The key observation

The idris2-jvm compiler **runs as a JVM process**. So while an `Elab` script cannot
touch the JVM, the **compiler driver can** — it already FFIs into a Java "assembler"
library (`io.github.mmhelloworld.idrisjvm.assembler.*`) that uses ASM. We put the
class introspection *there*, in the driver, and have the driver emit a normal Idris
source module before compilation proceeds. This is strictly more capable than the
reflection route and produces inspectable, committable source.

## 3. End-to-end flow

```
idris2 --cg jvm --jvm-ffi-import java/util/ArrayList,java/util/List  Main.idr
   │
   ├─ getCmdOpts            CommandLine.idr   → CLOpt: JvmFfiImport [..]
   ├─ stMain / updateEnv    Driver.idr:156    (search paths configured)
   ├─ preOptions  ◄──────── SetOptions.idr:390   ★ generation hook
   │     reflect classpath (ASM)
   │       → metadata ADTs
   │       → group by package
   │       → render one Idris module per package
   │       → write Java/Util.idr, Java/Lang.idr, …
   └─ loadMainFile          Driver.idr:202    (Main.idr imports Java.Util, now present)
```

The hook originally ran in `preOptions` and wrote `Java/Util.idr` next to the user's
sources; it now runs once all options are known and compiles the bindings under the
build directory (§5.10), which still guarantees the generated module is importable by
the time `loadMainFile` resolves imports.

## 4. Module & namespace layout

Generated bindings are organized by Java package and class:

- **One Idris module per Java package.** Module name = the package with each
  segment capitalized: `java/util/*` → `Java.Util` (file `Java/Util.idr`);
  `java/lang/*` → `Java.Lang`.
- **One namespace per class** inside that module, named after the simple class
  name: `java.util.List` → `namespace List`. Members are `List.add`, `List.size`.
- **Reserved simple names.** A class whose simple name is an Idris reserved word (`Type`,
  `Integer`, `Double`, or a keyword such as `data`) gets a trailing underscore everywhere —
  marker, namespace, qualified references and the demand-driven scan — so
  `org.objectweb.asm.Type` is used as `Type_.getObjectType`. The rule lives in `simpleType`, the
  single naming point. The class's import stub exists under both names, since a reserved name
  is valid inside a module name: `import Java.Lang.Integer`.
- **One marker type per class** at module top-level, named after the class
  (`data List : Type where [external]`). The top-level type `List` and the
  same-named `namespace List` coexist — this is exactly what an Idris `record`
  does (it yields a type `Foo` *and* a namespace `Foo` for its projections), so it
  is sound and the result reads like Java: `xs : List`, `List.add xs x`.
- **Cross-package reference types** are pulled in with `import`: `java.lang.Object`
  → `import Java.Lang`, used as `Object` (qualified `Java.Lang.Object` on clash).
- Because each class is its own namespace, **method-name overloading only needs
  disambiguation within a class** — `List.add` and `ArrayList.add` never collide.
- **Within-class overloads keep the same name** (see §4.1) — `add(E)` and `add(int,E)`
  are both `add`; the caller writes the unqualified `add …` and Idris picks by type.

### 4.1 Overloaded members: namespace-based overloading

A Java class often declares several methods with one name (`List.of` has 12 overloads).
Idris forbids two declarations sharing a fully-qualified name, but it *does* resolve an
**unqualified** name against every same-named candidate in scope, picking by argument and
return type at the call site. The generator leans on exactly that, so the user never has to
know a generated suffix:

- The **first** overload (declaration order) keeps the bare name directly under the class
  namespace. So `ArrayList.add` (qualified) and `add` (unqualified) both still resolve to it —
  backward-compatible with the "reads like Java" call form.
- Every **later** overload goes into an arity-tagged sub-namespace under the class
  (`namespace Add2`, `namespace Of1`, …), reusing the **same** member name. They are reachable
  unqualified, so `add xs i x` (3 args) resolves to `add(int,E)` purely by shape.
- The fully-qualified `Class.TagN.member` (e.g. `ArrayList.Add2.add`) is the **predictable
  escape hatch** for the one case unqualified resolution cannot handle: two overloads that
  *erase to the same Idris signature* (e.g. Java `int` vs `long`, both → `Int`), where an
  unqualified call is a genuine `Ambiguous elaboration` error. The tag is `<Member><arity>`,
  derived from the call site, not an opaque counter.

```idris
namespace Demo
  add  : Demo -> Object -> io Bool          -- add(E)        ← Demo.add / unqualified add
  size : Demo -> io Int
  namespace Add2
    add : Demo -> Int -> Object -> io ()     -- add(int,E)    ← unqualified add / Demo.Add2.add
```

This replaces the earlier scheme of numeric suffixes (`add_2`), whose names were
ordering-dependent and unguessable — and which the demand-driven scan (§5.9) could not even
surface, since the user could not predict the token to write.

### Generated module example

For `--jvm-ffi-import java/util/ArrayList,java/util/List`, the compiler writes
`Java/Util.idr`:

```idris
module Java.Util

import Java.Lang   -- Object marker type

%cg jvm

public export data List      : Type where [external]
public export data ArrayList : Type where [external]

namespace List
  %foreign "jvm:.add(i:java/util/List java/lang/Object boolean),java/util/List"
  prim__add : List -> Object -> PrimIO Bool
  export %inline
  add : HasIO io => List -> Object -> io Bool
  add xs x = primIO (prim__add xs x)

  %foreign "jvm:.size(i:java/util/List int),java/util/List"
  prim__size : List -> PrimIO Int
  export %inline
  size : HasIO io => List -> io Int
  size xs = primIO (prim__size xs)

namespace ArrayList
  %foreign "jvm:<init>(java/util/ArrayList),java/util/ArrayList"
  prim__new : PrimIO ArrayList
  export %inline
  new : HasIO io => io ArrayList
  new = primIO prim__new

  %foreign "jvm:.add(java/util/ArrayList java/lang/Object boolean),java/util/ArrayList"
  prim__add : ArrayList -> Object -> PrimIO Bool
  export %inline
  add : HasIO io => ArrayList -> Object -> io Bool
  add xs x = primIO (prim__add xs x)
```

Note the renderer used `i:java/util/List` (interface receiver →
`invokeinterface`) for `List`, but plain `java/util/ArrayList` (class receiver) for
`ArrayList`, driven by each owner's `ACC_INTERFACE` flag.

### Cyclic packages: umbrella module + re-export stubs

The "one module per package" layout above assumes the cross-package import graph is a
DAG. It is not in general: the JVM package graph is genuinely cyclic — e.g.
`java.lang.Iterable.iterator()` returns `java.util.Iterator`, while `java.util` types
name `java.lang.Object`, so `Java.Lang` and `Java.Util` would import each other. Idris
forbids cyclic module imports (there is no `.hs-boot`/forward-declaration escape hatch),
so the cyclic packages must share one compilation unit.

The renderer condenses the import graph into **strongly-connected components** and emits
one module per SCC:

- A **singleton** SCC (no cycle) renders exactly as the per-package module above — the
  common case (e.g. `--jvm-ffi-import java/util/ArrayList,java/util/List`) is unchanged.
- A **multi-package** SCC renders as a single **umbrella module**, named after the
  members' common path prefix (e.g. `Java`), with each package's declarations in a nested
  `namespace` (`namespace Lang`, `namespace Util`, `namespace Util.Function`). Nesting
  keeps fully-qualified names identical (`Java.Util.List` etc.), and the module imports
  only packages *outside* its SCC — an SCC is closed under mutual reachability, so the
  condensed graph (and the stub re-exports below) stay acyclic.
- For each member package a thin **re-export stub** is emitted so user `import Java.Util`
  keeps resolving: `module Java.Util` / `import public Java`.

Within the umbrella, declarations are emitted in **kind-grouped passes** (all opaque
`data` markers, then the functional-interface synonyms + `Inherits`/lambda infra, then the
`Inherits` instances, then the methods), each pass reopening every namespace. Because the
package graph is cyclic, no per-namespace ordering avoids forward references; grouping by
declaration kind makes every cross-namespace reference *backward*. (`mutual` is
insufficient on its own — it does not resolve forward references in interface-
implementation headers.)

The import graph (and the marker set) also covers the types a **functional interface's SAM
signature** names: `java.lang.Iterable` is rendered as a synonym spelling out
`Java.Util.Iterator Object`, so `Iterator` needs a marker, an arity (from the SAM's generic
signature) and a `java/lang → java/util` edge even when no imported member mentions it.
Importing `org/apache/commons/lang3/StringUtils` alone (which only *references* `Iterable`)
failed with `Undefined name Java.Util.Iterator` until `fiRefs` fed all three.

Two related details, independent of cycles but exercised by the same imports:

- **Builtin-modeled types** (`java.lang.String` → Idris `String`) get no marker, namespace
  or `Inherits` instances — `String` is reserved and the builtin stands in for it (the
  `Inherits String Object` infra connects it). They still drive the import graph.
- A functional-interface synonym whose SAM returns a *parameterised* type (e.g.
  `Iterable.iterator() : Iterator<T>`) erases the element to `Object`
  (`Iterator Java.Lang.Object`) rather than leaking an unbound type variable into the
  synonym's right-hand side.

## 5. Components

### 5.1 `ClasspathReflector.java` — the introspection half

Location: `idris-jvm-assembler/src/main/java/io/github/mmhelloworld/idrisjvm/assembler/`
(ASM is already a dependency, `idris-jvm-assembler/pom.xml`).

Given a binary class name it:

1. Resolves the class bytes — context classloader resource first, with a `jrt:/`
   filesystem fallback for JDK platform classes (see §7).
2. Runs a `ClassReader` + `ClassVisitor` to collect: owner internal name,
   `ACC_INTERFACE`, and per public member — name, raw JVM descriptor `(...)ret`,
   `ACC_STATIC`, constructor/method/field kind, declared exceptions.
3. Resolves, for each distinct reference type that appears, whether it is an
   interface (needed for the `i:` prefix, which the method descriptor alone cannot
   tell us).
4. Emits a **flat line-protocol string** (one member per line, `|`-delimited, plus
   an interface-type set). The Java side deliberately returns *raw* JVM info and
   does **not** translate to idris `jvm:` tokens — translation stays in Idris so it
   is unit-testable against the hand-written strings in `Asm.idr`.

### 5.2 `src/Compiler/Jvm/Reflection.idr` — the FFI bridge

```idris
%foreign jvm' "io/github/mmhelloworld/idrisjvm/assembler/ClasspathReflector" "reflect" "String" "String"
prim_reflect : String -> PrimIO String

reflectClass : HasIO io => String -> io ClassInfo   -- parse line-protocol → ADTs
```

### 5.3 `src/Compiler/Jvm/FfiGen.idr` — metadata ADTs + pure renderer

- ADTs: `JType` (`JPrim` / `JClass` / `JIface` / `JArray`), `MemberKind`,
  `MemberInfo`, `ClassInfo`.
- `descriptor : ClassInfo -> MemberInfo -> String` — assembles the `jvm:` string
  per the grammar in §6. **The load-bearing correctness piece**, golden-tested
  byte-for-byte against `Asm.idr`.
- `idrisSig : MemberInfo -> TTImp/String` — Idris type: `int→Int`, `boolean→Bool`,
  `double→Double`, `void→()`; reference types → the opaque per-class marker type;
  prims return `PrimIO ret`.
- `renderPackage : (pkg : String) -> List ClassInfo -> String` — emits one module:
  header, cross-package imports, marker `data` decls, then a `namespace <Class>`
  block per class with each member's low-level `%foreign` prim **plus** an idiomatic
  wrapper.
- Wrapper layer: `void→IO ()`; intra-class overload disambiguation; **subtyping
  via `Inherits`** (see below); and **null-safety** — a reference return that may be
  null is surfaced as `io (Maybe a)` (see §5.8). Further marshalling
  (`java.util` collections ⇄ `List`, `throws` → `IO (Either JThrowable a)`) is future work.

### 5.6 Parametric types from Java generics

The reflector emits each class's generic type-parameter names (the trailing field of
the `C|` line, e.g. `K,V`) and each method's raw generic signature (the trailing field
of the `M|` line, e.g. `<K:…;V:…>(TK;TV;)Ljava/util/Map<TK;TV;>;`). The generator
parses these (JVMS §4.7.9.1) so that marker types and signatures carry their type
parameters instead of being erased to `Object`:

- **Parameterised markers**: `data List : Type -> Type`, `data Map : Type -> Type -> Type`.
- **Shared type variables**: a Java type variable maps to one Idris type variable, so
  `Map.of(K,V,K,V,…)` — 20 *arguments* but only **two type parameters** — renders as
  `of : k -> v -> k -> v -> … -> io (Map k v)`, with *no* per-argument constraints.
  (This is what makes the elaborator's implicit binder tractable; no arity cap needed.)
- **Typed returns**: `ArrayList.get : ArrayList e -> Int -> io e` and `Map.get :
  Map k v -> a -> io v` — you get the element / value type back, not `Object`.
- Type-variable *names* clash with `Prelude` (`List`, `Map`, `Maybe`, …), so every type
  *reference* is fully qualified (`Java.Util.List e`); only the marker declaration and
  the namespace keep the bare name.
- Marker arities come from the `C|` line for imported classes and are otherwise inferred
  from generic-signature usage; erased usages of a parameterised type are padded with
  fresh type variables.

### 5.7 Subtyping (`Inherits`)

The generator reuses the compiler's own `Inherits`/`subtyping` idiom (as in `Asm.idr`):

- **Infra** in `Java.Lang`: `interface Inherits child parent` with `subtyping =
  believe_me`, the reflexive `Inherits a a`, and `Inherits String Object`. A universal
  `Inherits a Object` is deliberately *avoided* — it overlaps the reflexive instance on
  `Inherits Object Object` and makes resolution ambiguous; instead each class gets an
  explicit `Inherits (Child cv..) Object`.
- **Parameterised instances** from the reflected transitive supertypes:
  `Inherits (ArrayList e) (List e)`, `Inherits (HashMap k v) (Map k v)`, …
- **Receivers are direct** (`ArrayList e`, not an `Inherits`-bounded variable). This
  threads the type parameter cleanly from construction through use; a generic receiver
  would leave a fresh `ArrayList ?` unpinned and break inference. Subtyping is applied to
  reference-typed **parameters** (pass an `ArrayList` where a `Collection` is expected),
  and a value can be upcast explicitly with `subtyping`.
- **Inherited members are how a subclass reaches a supertype's methods.** Because the
  receiver is direct, `Collection.stream xs` rejects an `ArrayList`. Instead the reflector
  reports the public instance methods a class inherits (`M|` lines with an eighth field
  naming the declaring supertype, after the class's own members so `layout` leaves every
  existing name and overload tag alone), and they are rendered in the subclass's namespace:
  `ArrayList.toString`, `ArrayList.stream`. Supertypes are walked nearest first with
  `java.lang.Object` last (`toString`/`hashCode`/`equals`/`getClass` only); a method already
  seen under the same name and parameter types is skipped, bridges and non-public
  overrides included. The descriptor's owner and receiver stay the subclass, which the JVM
  resolves to the inherited method. The generic signature is rewritten from the declaring
  class's type variables into the subclass's by following the class signatures
  (`ArrayList<E> extends AbstractList<E>`, `Scanner implements Iterator<String>`); when a
  type argument cannot be expressed (a raw supertype, or a method type parameter that would
  capture a substituted variable) the signature is dropped and the erased descriptor is
  used.
- **Postfix calls.** `xs.size` is Idris sugar for applying the name `(.size)` to `xs`
  (records define both `size` and `(.size)`). For a member that the sources call that way
  the generator emits a `(.member)` twin beside the wrapper, with the wrapper's signature
  and body. It repeats the body rather than calling the wrapper because within an overload
  group every overload shares the wrapper's name, which would make `(.add) = add`
  ambiguous. Direct receivers are what make the twins usable: `(.size)` exists in every
  class that has a `size`, and the receiver's concrete type selects one. Under
  `Inherits`-bounded receivers a class's and its supertypes' twins would all apply. Each subtyped argument is
  ascribed to the prim's concrete type (`the (Collection e) (subtyping x)`) to discharge
  the constraint and pin the prim's type variables.

Note: a bare `String`/numeric literal into a freshly-constructed generic container needs
a type hint (annotate the constructor — `the (IO (ArrayList String)) ArrayList.new` — or
the first element). This is the usual literal-defaulting interaction with parameterised
FFI types, not specific to the generator.

Cross-package imports are emitted as **`import public`**: a generated module's API surfaces
other packages' types (`Java.Lang.Object`) and the `Inherits` interface/instances, so importers
— user code and sibling generated modules — must see them transitively to discharge those
constraints. (A plain `import` left `Inherits` invisible at the call site: `Undefined name
Java.Lang.Inherits`.)

### 5.8 Null-safety (`io (Maybe a)`)

A Java method may return `null`; if its binding is typed as a bare reference, the null leaks
into Idris as a non-`Maybe` value and crashes far from the cause. Reference returns judged
nullable are surfaced as `io (Maybe a)`:

- **Detection** is *annotation + curated list*. The reflector (`ClasspathReflector`) reads any
  return annotation whose simple name is `Nullable`/`CheckForNull` — method-level
  (`visitAnnotation`, JSR-305 / JetBrains) and TYPE_USE on the return (`visitTypeAnnotation` with
  `METHOD_RETURN`, jspecify) — and emits a trailing nullable field on the `M|` line. Because
  vanilla JDK bytecode carries no such annotations, the generator additionally consults a small
  curated list (`jdkNullableMethods`: `Map.{get,put,remove,putIfAbsent,replace}`,
  `Queue.{poll,peek}`, `Deque.*`, `NavigableSet.*`), matched against the class **and its
  reflected supertypes** so concrete subclasses (`HashMap`, `ArrayDeque`, …) inherit the policy.
- **Marshalling** reuses the existing idiom from `Asm.idr`: the prim keeps the raw return
  (`PrimIO a`, possibly null) and the wrapper maps `nullableToMaybe` over it
  (`nullableToMaybe <$> primIO …`), where `nullableToMaybe value = if isNull (believe_me value)
  then Nothing else Just value`. `isNull`/`nullableToMaybe` are emitted once into `Java.Lang`
  alongside the `Inherits`/`jlambda` infra. Only reference returns are wrapped — primitives/void
  never are.

So `HashMap.get : HashMap k v -> a -> io (Maybe v)`: a present key yields `Just v`, a missing
key `Nothing`.

### 5.8a Purity (plain functions instead of `io`)

A member is rendered without `HasIO io` / `PrimIO` when `isPureMember` holds: it is marked
side-effect free **and** its receiver, parameters and return are all immutable, and it does
not return `void`. The marker is one of

- a reflected method annotation with simple name `Pure`, `SideEffectFree`, or `Contract` with
  `pure = true` (the trailing field of the `M|` line);
- for an instance method, a class annotation `Immutable` or `ValueBased` (the trailing field of
  the `C|` line);
- the curated JDK tables `jdkImmutableClasses` / `jdkPureStaticClasses`, minus `jdkImpureStatics`.

The immutability condition is what separates this from the Java annotations' meaning: they say
"no side effects given the same heap" (`List.size` is `@Pure`), which is not referential
transparency. Immutable types are the primitives, `jdkImmutableClasses`, and the class itself
when it is annotated immutable; other imported classes' annotations are not consulted.

`jvmpure` / `--jvm-ffi-pure` (`Session.jvmPure`, applied by `forcePure`) mark members pure on the
user's word, skipping both conditions. A pure member with no arguments keeps its `PrimIO` prim
and is wrapped in `unsafePerformIO`, since a `%foreign` constant is not a call.

### 5.9 Demand-driven generation (source reference-scan)

Emitting each imported class's *entire* public API made compiling against a few JDK classes slow
(whole-program elaboration of dozens of unused members). The generator now emits **only the
members user code references**:

- Before rendering, the driver (`generateJvmFfiBindings`) scans the project sources — the entry
  files named on the command line plus every `.idr` under their directories — for two reference
  forms (`scanReferences`, lexical and deliberately over-approximating). Generated modules are
  excluded from the scan (their `@generated` header) so a stale prior generation does not re-pin
  every member. The two forms mirror the two call styles of §4.1:
  - **qualified** `(Class, member)` pairs from `Class.member` runs (including `Java.Util.X.m`) —
    keeps a **singleton** (non-overloaded) member; and
  - **bare** member names (the trailing identifier of every dotted run, so `add`, `Class.add`
    and `Class.Add2.add` all register `add`) — keeps an **overloaded** member *group*, since the
    intended call site is the unqualified `member`.
  - **postfix** member names (`xs.size`, `(f x).size`: a dotted component whose left neighbour
    is not a capitalised namespace component) — keeps the member in **every** generated class
    that has one, because the receiver's class is not known lexically, and turns on its
    `(.member)` twin.
- Members are laid out over the **full** member list first (overloads pushed into sub-namespaces,
  §4.1) so generated names stay stable regardless of what is pruned, and only then filtered. A
  whole overload group is kept as a unit (so unqualified resolution sees every candidate). A
  namespace with nothing kept is dropped. **Markers, `Inherits` instances, and the `Java.Lang`
  infra are always emitted** — only member bindings are pruned.
- For `tests/jvm/ffigen` (`ArrayList` using only `new`/`add`/`size`/`sort`/`get`) this cut the
  generated `Java.Util` from ~290 lines to ~100.

Tradeoff: the generated source now depends on usage, so it is less stable as a committed
artifact, and a reference the scan cannot see (member used fully unqualified, or reached only
through re-export) would be pruned and break the build. The scan is intentionally generous, and
over-approximation (emitting a spare member) is the safe direction. `renderAll`'s `refs`
parameter is `Maybe`: `Nothing` restores the unfiltered whole-API form.

### 5.4 CLI flag — `src/Idris/CommandLine.idr`

Add `JvmFfiImport (List String)` to `CLOpt` and a `MkOpt ["--jvm-ffi-import"] …`
entry (modeled on the existing `--source-dir` option). Comma-separated class list.

### 5.5 Generation hook — `src/Idris/JvmFfi.idr` (originally `Idris/SetOptions.idr`, see §5.10)

```idris
preOptions (JvmFfiImport classes :: opts) = do
  infos <- traverse reflectClass classes              -- ClassInfo carries its package
  d <- getDirs
  let root = fromMaybe "." (source_dir d)
  for_ (groupByPackage infos) $ \(pkg, cs) => do      -- one module per package
    let modPath = root </> pkgToPath pkg ++ ".idr"     -- "java/util" → "Java/Util.idr"
    coreLift $ do mkdirAll (dirOf modPath); writeFile modPath (renderPackage pkg cs)
  preOptions opts
```

### 5.10 Build integration (package file, build directory, Maven)

The first cut wrote the generated modules into the source tree and was driven only by
`--jvm-ffi-import`, which left real projects (the Spring Boot library hand-writes ~80 bindings)
unable to adopt it. The generator is now driven by the build:

- **Package file fields.** `jvmimports = "java/util/ArrayList, java/util/HashMap"` names the
  classes (comma-separated internal names); `jvmclasspath = "..."` optionally names jars/dirs to
  resolve them against. `--jvm-ffi-import` still works for a plain `idris2 Main.idr` compile and
  is merged with the package's list in a package build. A `--jvm-classpath` on the command line
  (what a build tool passes) takes precedence over the package's `jvmclasspath`.
- **Class imports.** `import Java.Util.ArrayList` requests `java/util/ArrayList` without any
  package-file entry. The generation hook reads the import lines of the scanned sources
  (lexically, like the reference scan); a name that is not an Idris module (no source under the
  source dir, no TTC on the search path outside `jvm-ffi`) is mapped back to class candidates
  (`classCandidates`: package segments lower-cased at the first letter, last segment as written,
  without an escape underscore, and with `_` as `$`) and the first one that reflects is added to
  the requested classes. Each requested class gets a stub `module Java.Util.ArrayList` that
  `import public`s its package module, so the layout and the SCC handling are unchanged. An
  import that is neither is recorded (`jvmFfiNotFound`) and the ordinary `ModuleNotFound` error
  adds the class that was looked for. In a running session (`loadMainFile`), a file that imports
  a not-yet-existing module that could be a class triggers the generation again
  (`refreshJvmFfiBindings`); it costs nothing while every import resolves.
- **Nothing is written into the source tree.** Generated sources go to
  `<build dir>/jvm-ffi/src/<Pkg>.idr` and are compiled, as their own little source tree (the
  source and build directories are switched for the duration of `buildAll`), into
  `<build dir>/jvm-ffi/ttc/<ttc version>/`. That `ttc` directory is then added to the import
  search path (`addExtraDir`), so `import Java.Util` resolves exactly like a module from an
  installed package: `ModTree` finds no source for it under the project's source dir, assumes
  it lives in a package directory, and `nsToPath` finds the TTC. Generated files are rewritten
  only when their contents change, so repeated loads (every IDE `:load`, every REPL start)
  reuse the TTCs.
- **When it runs.** Once every option is known, in three places: `Idris.Package.prepareCompilation`
  (after `preOptions`, before `buildAll` of the package's own modules), `Idris.Package.findIpkg`
  (REPL / IDE sessions that pick up the package file), and `Idris.Driver` right after `preOptions`
  for the plain-compile form. Generation lives in `Idris.JvmFfi` because compiling the generated
  modules needs `Idris.ModTree`, which `Idris.SetOptions` cannot import.
- **Maven.** `idris-maven-plugin`'s `compile`/`package`/`test` goals pass the project's resolved
  compile (or test) classpath as `--jvm-classpath`, so `jvmimports` resolves the project's own
  dependencies, not only the JDK. The ipkg stays the single source of truth for *which* classes.
- **Reference scan.** For a package build the scan covers the package's listed modules (and
  main); for a plain compile, the entry files and every `.idr` under their directories.

Known limitation, deliberately deferred: a **library** whose own modules import generated
bindings (the Spring Boot case) also needs those bindings *installed* with it, and two libraries
generating the same package module (`Java.Util`) with different pruned member sets would clash
on the import path. The next step is a full-API mode plus installing the generated TTCs
alongside the package, or namespacing a library's generated modules under its own prefix.

## 6. The `jvm:` descriptor grammar (reference)

From `src/Compiler/Jvm/Foreign.idr` and `InferredType.idr`:

```
jvm:<spec>(<type> <type> … <ret>),<owner>
```

- **spec prefix**: *(none)* = static · `.` = instance · `<init>` = constructor ·
  `#name` = field get · `#=name` = field set.
- **Instance members list the receiver as the FIRST type** inside the parens; the
  return type is always **last**.
- **Constructor**: parens = params ++ [retClass]; owner = the constructed class.
- **Type tokens**: primitives spelled out (`int boolean void char long double …`);
  reference types as slash-FQN (`java/lang/String`), nested with `$`
  (`java/util/AbstractMap$SimpleImmutableEntry`); arrays prefix `[`; interface
  receiver/argument prefix `i:`.

## 7. Risks & limitations

- **JDK-module resolution (primary risk).** On JDK 9+, `java.*` classes live in
  modules, not on the classpath, so `getResourceAsStream("java/util/ArrayList.class")`
  returns null. The reflector falls back to the `jrt:/` filesystem
  (`FileSystems.getFileSystem(URI.create("jrt:/"))`, reading
  `/modules/<module>/<path>.class`) for platform classes, and uses the classloader
  resource for user jars.
- **Interface params.** The receiver's interface-ness comes from the owner's
  `ACC_INTERFACE`. Whether each *argument* type is an interface requires resolving
  that type; the reflector emits an interface-type set so the renderer can mark
  `i:` correctly. The initial spike may mark only the receiver.
- **Generics** are parsed from generic signatures into parameterised types (§5.6).
  Remaining gaps: wildcards/variance are erased to their bound; non-identity generic
  supertypes (`class Foo<X> implements Bar<List<X>>`) fall back to fresh type vars rather
  than the precise argument; inner-class type signatures (`Map.Entry<K,V>`) keep the
  outer type only; and the high-arity `Inherits`-binder cost is gone (no cap needed).
- **User jars.** JDK classes always resolve; user classes must be on the compiler
  process's JVM classpath (via the launcher / `JAVA_OPTS` / `CLASSPATH`).
- **Static methods on interfaces** (`List.of`, `List.copyOf`, `Map.of`, …) — *fixed*.
  The JVM requires these to be invoked via an `InterfaceMethodref`. The generator now
  prefixes the static owner with `i:` (`jvm:of(…),i:java/util/List`) when the class is an
  interface, and `Codegen.JvmStaticMethodCall` detects that prefix, strips it, and passes
  `isInterface=true` to `invokeMethod` (it was hardcoded `False`). The two-line backend
  change in `src/Compiler/Jvm/Codegen.idr` is part of this feature.
- **High-arity subtyping cap.** Wrappers genericize each reference arg into an `Inherits`
  constraint; beyond `maxGenericArgs` (8) the member falls back to concrete types so the
  elaborator's implicit binder does not overflow (e.g. `Map.of`'s 20-parameter overload).
- **Cost.** *Largely addressed* (§5.9). The generator now emits only the members user code
  references (source reference-scan), rather than each class's entire public API, which is the
  dominant cost under idris-jvm's whole-program compilation. Transitive supertype *markers* are
  still all emitted (they are one line each and needed for `Inherits`). Remaining gap: the scan
  is lexical and over-approximating, and does not see fully-unqualified or re-exported references
  — such a reference would be pruned and break the build, so qualified member access is assumed.

## 8. Verification

1. **Golden descriptors (pure, fast):** unit-check `descriptor` output against the
   hand-written strings in `Asm.idr` (ArrayList / Collection / Map), byte-for-byte.
2. **Reflector incl. JDK:** `ClasspathReflector.reflect("java/util/ArrayList")`
   returns members (proves the `jrt:/` platform fallback).
3. **Generation wired:** the `--jvm-ffi-import` run writes `Java/Util.idr` (module
   `Java.Util`, namespaces `ArrayList`/`List`) before `Main` compiles, and
   `import Java.Util` resolves.
4. **Runtime:** `Main` builds an `ArrayList`, `add`s via generated wrappers, reads
   `size`, sorts via a `jlambda` `Comparator`, reads a typed element; then exercises
   **null-safety** — `HashMap.get` returns `io (Maybe v)`, a hit prints `Just`'s value and a
   miss prints on `Nothing`. The `run` script also asserts **demand-driven pruning** (referenced
   `size` kept, unreferenced `clear` omitted). Diff against `tests/jvm/ffigen/expected`.
5. Build with `IDRIS2_BOOT=~/bin/idris2-0.8.3/exec/idris2`. Reflector (Java) changes need the
   assembler jar rebuilt and copied into `build/exec/idris2_app/` (`make` does not refresh it).
