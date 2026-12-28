||| Pure rendering of JVM FFI binding modules from reflected class metadata.
|||
||| The compiler driver reflects classes off the classpath (see `ClasspathReflector`
||| + `Compiler.Jvm.Reflection`), builds the `ClassInfo` values below, and calls
||| `renderAll` to produce one Idris source module per Java package. This module is
||| deliberately dependency-light (only `Data.List`/Prelude) so the descriptor
||| renderer can be exercised on its own, independent of the rest of the compiler.
|||
||| Descriptor grammar produced here (see `src/Compiler/Jvm/Foreign.idr`):
|||   jvm:<spec>(<type> <type> ... <ret>),<owner>
||| where <spec> is the bare name (static), ".name" (instance), "<init>" (ctor),
||| "#name"/"#=name" (field get/set); instance members list the receiver as the
||| first paren type and the return type last; interface receivers/args carry an
||| "i:" prefix.
module Compiler.Jvm.FfiGen

import Data.List

import Parser.Lexer.Source

%hide Prelude.print

--------------------------------------------------------------------------------
-- Metadata ADTs (populated by the reflector / FFI bridge)
--------------------------------------------------------------------------------

public export
data PrimTy = PBool | PByte | PChar | PShort | PInt | PLong | PFloat | PDouble | PVoid

||| A JVM type as it appears in a member signature.
||| `JRef isInterface internalName` — `isInterface` decides the `i:` prefix.
public export
data JType
  = JPrim PrimTy
  | JRef Bool String
  | JArray JType

public export
data MemberKind
  = Static
  | Instance
  | Ctor
  | FieldGet Bool   -- isStatic
  | FieldSet Bool   -- isStatic

public export
record MemberInfo where
  constructor MkMember
  jname   : String        -- JVM member name: "add", "size", "<init>", "JAVA_VERSION"
  kind    : MemberKind
  params  : List JType     -- erased param types from the descriptor (drives the jvm: string)
  ret     : JType          -- erased return type
  throws  : Bool
  genSig  : String         -- raw JVM generic method signature ("" when non-generic)
  nullable : Bool          -- return may be null (from a reflected @Nullable, OR a curated JDK method)
  declaredIn : String      -- the supertype an inherited method comes from ("" for the class's own members)
  pureAnn : Bool           -- annotated as pure (@Pure, @SideEffectFree, @Contract(pure = true))
  pureForced : Bool        -- named as pure by the user (`jvmpure`): taken on trust, see `forcePure`

||| A referenced Java functional interface (single abstract method, e.g. `Comparator`),
||| detected by the reflector. Drives the `jlambda`-based binding so an Idris function can
||| be passed where the interface is expected, instead of constructing the interface value.
public export
record FuncIface where
  constructor MkFuncIface
  fiBinary   : String        -- interface internal name, e.g. "java/util/Comparator"
  fiSam      : String        -- single-abstract-method name, e.g. "compare"
  fiParams   : List JType    -- SAM erased param types
  fiRet      : JType         -- SAM erased return type
  fiGenSig   : String        -- SAM generic signature when declared on this interface ("" otherwise)
  fiTyParams : List String   -- this interface's own formal type params (for signature threading)

public export
record ClassInfo where
  constructor MkClass
  binary     : String        -- internal name, e.g. "java/util/ArrayList"
  isIface    : Bool
  members    : List MemberInfo
  supers     : List String    -- transitive supertypes (internal names, excl. Object)
  superArities : List (String, Nat)  -- arity of each supertype's own generic params (for parameterised markers)
  funcIfaces : List FuncIface  -- referenced functional interfaces (for jlambda bindings)
  typeParams : List String    -- generic type-parameter names, e.g. ["K","V"] (arity)
  immutable  : Bool           -- annotated as immutable (@Immutable, the JDK's @ValueBased)

--------------------------------------------------------------------------------
-- Small string helpers (avoid String.split: the released boot's fastPack path
-- has mis-handled CONS in the past — see project memory load_crash)
--------------------------------------------------------------------------------

joinBy : String -> List String -> String
joinBy _   []        = ""
joinBy _   [x]       = x
joinBy sep (x :: xs) = x ++ sep ++ joinBy sep xs

splitOn : Char -> String -> List String
splitOn c s = go [] [] (unpack s)
  where
    go : List Char -> List String -> List Char -> List String
    go cur acc []        = reverse (pack (reverse cur) :: acc)
    go cur acc (x :: xs) =
      if x == c then go [] (pack (reverse cur) :: acc) xs
                else go (x :: cur) acc xs

capitalize : String -> String
capitalize s = case unpack s of
  []        => s
  (c :: cs) => pack (toUpper c :: cs)

sanitizeType : String -> String
sanitizeType = pack . map (\c => if c == '$' then '_' else c) . unpack

-- "java/util/ArrayList" -> (["java","util"], "ArrayList")
splitBinary : String -> (List String, String)
splitBinary s = case reverse (splitOn '/' s) of
  []          => ([], s)
  (cls :: rp) => (reverse rp, cls)

packageOf : String -> String
packageOf s = joinBy "/" (fst (splitBinary s))

-- The names the parser reserves for the primitive types (`Parser.Rule.Source.reservedNames`).
reservedTypeNames : List String
reservedTypeNames =
  [ "Type", "Int", "Int8", "Int16", "Int32", "Int64", "Integer"
  , "Bits8", "Bits16", "Bits32", "Bits64"
  , "String", "Char", "Double", "Lazy", "Inf", "Force", "Delay"
  ]

-- A JVM simple class name that cannot be an Idris identifier (a reserved name such as `Type` or
-- `Integer`, or a keyword such as `data`) gets a trailing underscore everywhere it is used:
-- marker, namespace, qualified references and the reference scan, so `org/objectweb/asm/Type`
-- is `Type_.getObjectType` and `java/lang/Integer` is `Integer_.parseInt`.
escapeReserved : String -> String
escapeReserved n = if n `elem` (reservedTypeNames ++ keywords) then n ++ "_" else n

-- java/lang/String is the Idris `String` and has no marker, so its namespace keeps the name.
export
simpleType : String -> String
simpleType s = if s == "java/lang/String" then "String"
               else escapeReserved (sanitizeType (snd (splitBinary s)))

moduleName : String -> String
moduleName pkg = joinBy "." (map capitalize (splitOn '/' pkg))

||| The module a class is importable as: `java/util/ArrayList` is `Java.Util.ArrayList`, a
||| nested `java/util/Map$Entry` is `Java.Util.Map_Entry` (the name its namespace has).
export
classModuleName : String -> String
classModuleName bin = moduleName (packageOf bin) ++ "." ++ simpleType bin

||| The JVM classes an imported module name may stand for, most likely first, as internal
||| names; empty when it cannot name a class. The inverse of `classModuleName`: package segments
||| get their first letter lowered, and the last segment is tried as written, without the
||| trailing underscore of an escaped name (`Type_`), and as a nested class (`Map_Entry`).
export
classCandidates : String -> List String
classCandidates modName =
  case reverse (splitOn '.' modName) of
    (cls :: pkgRev@(_ :: _)) =>
      if all wellFormed (cls :: pkgRev)
        then let pkg = joinBy "/" (map decapitalize (reverse pkgRev))
             in map (\c => pkg ++ "/" ++ c) (nub ([cls] ++ unescaped cls ++ [nested cls]))
        else []
    _ => []
  where
    wellFormed : String -> Bool
    wellFormed seg = case unpack seg of
                       (c :: _) => isUpper c
                       []       => False
    decapitalize : String -> String
    decapitalize seg = case unpack seg of
                         (c :: cs) => pack (toLower c :: cs)
                         []        => seg
    unescaped : String -> List String
    unescaped cls = case reverse (unpack cls) of
                      ('_' :: rest@(_ :: _)) => [pack (reverse rest)]
                      _                      => []
    nested : String -> String
    nested = pack . map (\c => if c == '_' then '$' else c) . unpack

modulePath : String -> String
modulePath pkg = joinBy "/" (map capitalize (splitOn '/' pkg))

-- Fully-qualified Idris type name (e.g. "Java.Util.List") used for *references*, so a
-- generated marker like List/Map/Maybe never collides with a Prelude name. The marker's
-- own declaration and its namespace stay bare (they live in this module).
qualName : String -> String
qualName bin = moduleName (packageOf bin) ++ "." ++ simpleType bin

countNames : Nat -> List String
countNames Z     = []
countNames (S k) = countNames k ++ ["arg" ++ show k]

indentBlock : String -> String
indentBlock s = joinBy "\n" (map indentLine (splitOn '\n' s))
  where
    -- Leave blank lines empty; indenting them emits trailing whitespace.
    indentLine : String -> String
    indentLine "" = ""
    indentLine l  = "  " ++ l

--------------------------------------------------------------------------------
-- Type rendering
--------------------------------------------------------------------------------

-- A JVM type that Idris models with a builtin rather than an [external] marker.
isBuiltinRef : String -> Bool
isBuiltinRef n = n == "java/lang/String"

primTok : PrimTy -> String
primTok PBool   = "boolean"
primTok PByte   = "byte"
primTok PChar   = "char"
primTok PShort  = "short"
primTok PInt    = "int"
primTok PLong   = "long"
primTok PFloat  = "float"
primTok PDouble = "double"
primTok PVoid   = "void"

-- descriptor token (inside the parentheses / as owner)
tok : JType -> String
tok (JPrim p)    = primTok p
tok (JRef i n)   = if i then "i:" ++ n else n
tok (JArray t)   = "[" ++ tok t

idrisPrim : PrimTy -> String
idrisPrim PBool   = "Bool"
idrisPrim PByte   = "Bits8"
idrisPrim PChar   = "Char"
idrisPrim PShort  = "Int16"
idrisPrim PInt    = "Int"
idrisPrim PLong   = "Bits64"
idrisPrim PFloat  = "Double"
idrisPrim PDouble = "Double"
idrisPrim PVoid   = "()"

-- Idris-level type for a member parameter / return slot.
idrisTy : JType -> String
idrisTy (JPrim p)  = idrisPrim p
idrisTy (JRef _ n) = if isBuiltinRef n then "String" else simpleType n
idrisTy (JArray _) = "Object"   -- arrays opaque for the spike

--------------------------------------------------------------------------------
-- Descriptor assembly
--------------------------------------------------------------------------------

isInstanceKind : MemberKind -> Bool
isInstanceKind Instance      = True
isInstanceKind (FieldGet b)  = not b
isInstanceKind (FieldSet b)  = not b
isInstanceKind _             = False

specStr : MemberInfo -> String
specStr m = case kind m of
  Static       => jname m
  Instance     => "." ++ jname m
  Ctor         => "<init>"
  FieldGet _   => "#" ++ jname m
  FieldSet _   => "#=" ++ jname m

ownerOf : ClassInfo -> MemberInfo -> String
ownerOf ci m = case kind m of
  Ctor   => case ret m of
              JRef _ n => n
              _        => binary ci
  -- A static method declared on an interface must be invoked via an InterfaceMethodref;
  -- the "i:" owner prefix signals that to the backend (Codegen, JvmStaticMethodCall).
  Static => if isIface ci then "i:" ++ binary ci else binary ci
  _      => binary ci

export
descriptor : ClassInfo -> MemberInfo -> String
descriptor ci m =
  let recv   = if isInstanceKind (kind m) then [tok (JRef (isIface ci) (binary ci))] else []
      inside = recv ++ map tok (params m) ++ [tok (ret m)]
  in "jvm:" ++ specStr m ++ "(" ++ joinBy " " inside ++ ")," ++ ownerOf ci m

--------------------------------------------------------------------------------
-- Member name disambiguation (only needed within a class — namespaces separate
-- classes, so cross-class clashes cannot happen).
--
-- Java overloads share a name, but Idris forbids two declarations with the same
-- fully-qualified name. Rather than suffix the extras with unguessable numbers
-- (`add_2`), we exploit Idris's namespace-based overloading: every overload keeps
-- the SAME function name, and the extras are pushed into a sub-namespace, so an
-- *unqualified* call (`add x y`) resolves by argument/return type at the call site
-- — the caller never needs to know which overload they want. See `layout`.
--------------------------------------------------------------------------------

-- Idris reserved words that can legally be Java member names (e.g. List.of); a
-- generated function with such a name fails to parse, so suffix it with '_'.
idrisKeywords : List String
idrisKeywords =
  [ "of", "in", "do", "let", "case", "if", "then", "else", "where", "with"
  , "data", "record", "namespace", "rewrite", "forall", "mutual", "parameters"
  , "using", "impossible", "auto", "default", "total", "partial", "covering"
  , "interface", "implementation", "module", "import", "public", "export"
  , "private", "infix", "infixl", "infixr", "prefix" ]

sanitizeName : String -> String
sanitizeName n = if n `elem` idrisKeywords then n ++ "_" else n

-- Constructors become `new` (no-arg) / `newN` (N-arg) so the zero-arg ctor reliably
-- gets the clean `new` name regardless of declaration order; collisions among
-- same-arity ctors are overloaded like any other member (see `layout`).
idrisMemberName : MemberInfo -> String
idrisMemberName m = case kind m of
  Ctor => let n = length (params m) in if n == 0 then "new" else "new" ++ show n
  _    => sanitizeName (jname m)

-- drop a single trailing '_' (keyword-sanitised names like "of_") for a tidy sub-namespace tag
dropTrailingUnderscore : String -> String
dropTrailingUnderscore s = case reverse (unpack s) of
  ('_' :: cs) => pack (reverse cs)
  _           => s

-- make `cand` unique against `used` by appending _2/_3…
uniqueIn : List String -> String -> String
uniqueIn used cand = if cand `elem` used then bump 2 else cand
  where bump : Nat -> String
        bump n = let c = cand ++ "_" ++ show n in if c `elem` used then bump (S n) else c

-- Where a member sits inside its class namespace.
public export
record Placement where
  constructor MkPlacement
  callName : String          -- the (shared) function name used at the call site
  subNs    : Maybe String    -- Nothing = directly under the class namespace (canonical/singleton)
  minfo    : MemberInfo

-- Group a class's members by their base idris name. A name shared by >1 member is
-- *overloaded*: the first (declaration order) keeps the bare name directly under the class
-- namespace — so `Class.member` and the unqualified `member` both resolve to it — and every
-- later overload goes into an arity-tagged sub-namespace (`namespace Member2`) under the SAME
-- name. Idris then disambiguates an unqualified `member` call by argument/return type; the
-- fully-qualified `Class.MemberN.member` is the predictable escape hatch for the rare case
-- where two overloads erase to the same Idris signature (e.g. int vs long → Int).
layout : List MemberInfo -> List Placement
layout ms = go [] [] ms
  where
    base : MemberInfo -> String
    base = idrisMemberName
    multiplicity : String -> Nat
    multiplicity b = length (filter (== b) (map base ms))
    go : (seenBare : List String) -> (usedTags : List String) -> List MemberInfo -> List Placement
    go _    _    []          = []
    go seen used (m :: rest) =
      let b = base m in
      if multiplicity b <= 1
        then MkPlacement b Nothing m :: go seen used rest
        else if not (b `elem` seen)
          then MkPlacement b Nothing m :: go (b :: seen) used rest
          else let tag = uniqueIn used (capitalize (dropTrailingUnderscore b) ++ show (length (params m)))
               in MkPlacement b (Just tag) m :: go seen (tag :: used) rest

||| The names a class's members are called by (`add`, `new1`, `of_`), each once.
export
memberNames : ClassInfo -> List String
memberNames ci = nub (map callName (layout (members ci)))

-- A member's prim name, unique within the class namespace. A non-overloaded member, and the
-- canonical member of an overloaded group, keep the clean `prim__<name>`; each extra overload
-- uses its (already-uniquified) sub-namespace tag instead. This matters because the wrapper
-- names of a group are intentionally shared (overloading resolves them by type), but their prims
-- must not be — two overloads can erase to the SAME prim type, so a shared `prim__<name>` would
-- resolve ambiguously from inside a wrapper body. The tag (e.g. `Append1_4`) differs in case from
-- the canonical lowercase name, so the canonical `prim__append` never clashes with `prim__Append1_4`.
export
primNameOf : Placement -> String
primNameOf pl = case subNs pl of
  Nothing  => "prim__" ++ callName pl
  Just tag => "prim__" ++ tag

--------------------------------------------------------------------------------
-- Source rendering
--------------------------------------------------------------------------------

indexed : List a -> List (Nat, a)
indexed = go 0
  where go : Nat -> List a -> List (Nat, a)
        go _ []        = []
        go i (x :: xs) = (i, x) :: go (S i) xs

rangeN : Nat -> List Nat
rangeN Z     = []
rangeN (S k) = rangeN k ++ [k]

lowerName : String -> String
lowerName s = case unpack s of
  []        => s
  (c :: cs) => pack (toLower c :: cs)

-- parenthesise a type only if it is a multi-word application (needs grouping as an arg)
paren : String -> String
paren s = if ' ' `elem` unpack s then "(" ++ s ++ ")" else s

applyTy : String -> List String -> String
applyTy h []   = h
applyTy h args = h ++ " " ++ joinBy " " args

--------------------------------------------------------------------------------
-- Generic signature parsing (JVMS 4.7.9.1): shared type variables / applied types
--------------------------------------------------------------------------------

data GType
  = GVar String              -- type variable  T<name>;
  | GCls String (List GType) -- class type + type arguments
  | GArr GType
  | GP PrimTy
  | GVoid

-- skip a balanced <...> group at the head (a method's formal type-parameter block)
skipAngles : List Char -> List Char
skipAngles ('<' :: cs) = go 1 cs
  where go : Nat -> List Char -> List Char
        go _     []          = []
        go 1     ('>' :: cs) = cs
        go d     ('>' :: cs) = go (minus d 1) cs
        go d     ('<' :: cs) = go (S d) cs
        go d     (_  :: cs)  = go d cs
skipAngles cs = cs

mutual
  parseG : List Char -> Maybe (GType, List Char)
  parseG ('T' :: cs) = let (nm, rest) = break (== ';') cs in
                       case rest of
                         (';' :: rest') => Just (GVar (pack nm), rest')
                         _              => Nothing
  parseG ('L' :: cs) =
    let (nm, rest) = break (\c => c == '<' || c == ';') cs in
    case rest of
      ('<' :: rest') => do (args, afterArgs) <- parseGArgs rest' []
                           -- drop any inner-class suffix up to the closing ';'
                           let rest'' = drop 1 (snd (break (== ';') afterArgs))
                           Just (GCls (pack nm) args, rest'')
      (';' :: rest') => Just (GCls (pack nm) [], rest')
      _              => Nothing
  parseG ('[' :: cs) = case parseG cs of
                         Just (t, rest) => Just (GArr t, rest)
                         Nothing        => Nothing
  parseG ('Z' :: cs) = Just (GP PBool, cs)
  parseG ('B' :: cs) = Just (GP PByte, cs)
  parseG ('C' :: cs) = Just (GP PChar, cs)
  parseG ('S' :: cs) = Just (GP PShort, cs)
  parseG ('I' :: cs) = Just (GP PInt, cs)
  parseG ('J' :: cs) = Just (GP PLong, cs)
  parseG ('F' :: cs) = Just (GP PFloat, cs)
  parseG ('D' :: cs) = Just (GP PDouble, cs)
  parseG ('V' :: cs) = Just (GVoid, cs)
  parseG _           = Nothing

  -- parse type arguments until the closing '>'
  parseGArgs : List Char -> List GType -> Maybe (List GType, List Char)
  parseGArgs ('>' :: cs) acc = Just (reverse acc, cs)
  parseGArgs ('*' :: cs) acc = parseGArgs cs (GCls "java/lang/Object" [] :: acc)  -- wildcard
  parseGArgs ('+' :: cs) acc = pArg cs acc
  parseGArgs ('-' :: cs) acc = pArg cs acc
  parseGArgs cs          acc = pArg cs acc

  pArg : List Char -> List GType -> Maybe (List GType, List Char)
  pArg cs acc = case parseG cs of
                  Just (t, rest) => parseGArgs rest (t :: acc)
                  Nothing        => Nothing

parseGParams : List Char -> List GType -> Maybe (List GType, List Char)
parseGParams (')' :: cs) acc = Just (reverse acc, cs)
parseGParams cs          acc = case parseG cs of
                                 Just (t, rest) => parseGParams rest (t :: acc)
                                 Nothing        => Nothing

-- (param types, return type) from a method generic signature, after its formal params
parseMethodGSig : String -> Maybe (List GType, GType)
parseMethodGSig sig = case skipAngles (unpack sig) of
  ('(' :: cs) => case parseGParams cs [] of
    Just (ps, rest) => case parseG rest of
      Just (r, _) => Just (ps, r)
      Nothing     => Nothing
    Nothing => Nothing
  _ => Nothing

methodGTypes : MemberInfo -> Maybe (List GType, GType)
methodGTypes m = if genSig m == "" then Nothing else parseMethodGSig (genSig m)

--------------------------------------------------------------------------------
-- Arity map: how many type parameters each marker type takes
--------------------------------------------------------------------------------

collectGArities : GType -> List (String, Nat)
collectGArities (GVar _)     = []
collectGArities (GCls n as)  = (n, length as) :: concatMap collectGArities as
collectGArities (GArr t)     = collectGArities t
collectGArities (GP _)       = []
collectGArities GVoid        = []

-- max arity observed for a type, from imported classes and from generic-signature usage
arityOf : List (String, Nat) -> String -> Nat
arityOf tbl n = foldl (\acc, (k, v) => if k == n then max acc v else acc) 0 tbl

arityTable : List ClassInfo -> List (String, Nat)
arityTable classes =
  let declared = map (\ci => (binary ci, length (typeParams ci))) classes
      -- supertypes are referenced but not reflected as full classes; the reflector reports
      -- their own generic arity so a marker like `AbstractList` is parameterised, not bare.
      fromSupers = concatMap superArities classes
      used = concatMap (\ci => concatMap memberUses (members ci)) classes
      -- a SAM's generic signature is a usage too (`Iterable.iterator() : Iterator<T>` pins
      -- Iterator's arity even when no imported member mentions it)
      fromSams = concatMap samUses (concatMap funcIfaces classes)
  in declared ++ fromSupers ++ used ++ fromSams
  where memberUses : MemberInfo -> List (String, Nat)
        memberUses m = case methodGTypes m of
          Just (ps, r) => concatMap collectGArities (r :: ps)
          Nothing      => []
        samUses : FuncIface -> List (String, Nat)
        samUses f = if fiGenSig f == "" then []
                    else case parseMethodGSig (fiGenSig f) of
                           Just (ps, r) => concatMap collectGArities (r :: ps)
                           Nothing      => []

--------------------------------------------------------------------------------
-- Type rendering (parameterised)
--------------------------------------------------------------------------------

renderG : GType -> String
renderG (GVar k)     = lowerName k
renderG (GCls n as)  = if isBuiltinRef n then "String"
                       else applyTy (qualName n) (map (paren . renderG) as)
renderG (GArr _)     = "Object"
renderG (GP p)       = idrisPrim p
renderG GVoid        = "()"

-- erased JType -> Idris, padding parameterised markers with fresh type vars (seed-unique)
renderErased : (String -> Nat) -> (seed : String) -> JType -> String
renderErased ar seed (JPrim p)  = idrisPrim p
renderErased ar seed (JArray _) = "Object"
renderErased ar seed (JRef _ n) =
  if isBuiltinRef n then "String"
  else applyTy (qualName n) (map (\j => seed ++ show j) (rangeN (ar n)))

-- Like `renderErased` but fills a referenced type's parameter slots with `Object` rather than
-- fresh `seedN` type variables. Used where the surrounding term has nowhere to bind those
-- variables — notably the functional-interface synonym RHS, whose SAM may return a
-- parameterised type (`Iterable`'s `iterator() : Iterator<T>`) that would otherwise leak an
-- unbound `s_0`. The element type is erased to `Object`, matching the descriptor.
renderErasedObj : (String -> Nat) -> JType -> String
renderErasedObj ar (JPrim p)  = idrisPrim p
renderErasedObj ar (JArray _) = "Object"
renderErasedObj ar (JRef _ n) =
  if isBuiltinRef n then "String"
  else applyTy (qualName n) (replicate (ar n) (qualName "java/lang/Object"))

--------------------------------------------------------------------------------
-- Functional-interface (SAM) threading
--------------------------------------------------------------------------------

-- substitute type variables (by name) in a parsed generic type
substG : List (String, GType) -> GType -> GType
substG sub (GVar k)    = case lookup k sub of
                           Just t  => t
                           Nothing => GVar k
substG sub (GCls n as) = GCls n (map (substG sub) as)
substG sub (GArr t)    = GArr (substG sub t)
substG _   t           = t

-- head reference-type binary of a shape (used to spot a functional-interface argument)
gHead : GType -> Maybe String
gHead (GCls n _) = Just n
gHead _          = Nothing

gArgs : GType -> List GType
gArgs (GCls _ as) = as
gArgs _           = []

jHead : JType -> Maybe String
jHead (JRef _ n) = Just n
jHead _          = Nothing

-- type variables (Idris-cased) referenced by a parsed generic type
gVars : GType -> List String
gVars (GVar k)    = [lowerName k]
gVars (GCls _ as) = concatMap gVars as
gVars (GArr t)    = gVars t
gVars _           = []

-- The Idris function type a callback parameter accepts, e.g. "e -> e -> Int" for
-- `Comparator<e>`. When the SAM's own generic signature is known we thread the call-site
-- type arguments through it; otherwise we fall back to the erased (Object-typed) form.
samFnType : (String -> Nat) -> FuncIface -> (callArgs : List GType) -> String
samFnType ar fi callArgs =
  case (callArgs, parseMethodGSig (fiGenSig fi)) of
    (_ :: _, Just (ps, r)) =>
      let sub = zip (fiTyParams fi) callArgs
          ps' = map (substG sub) ps
      in joinBy " -> " (map (paren . renderG) ps' ++ [paren (renderG (substG sub r))])
    _ =>
      joinBy " -> " (map (renderErased ar "s_") (fiParams fi) ++ [renderErased ar "s_" (fiRet fi)])

-- per-argument plan for the wrapper
record Spec where
  constructor MkSpec
  prT : String        -- concrete type used by the prim
  sgT : String        -- wrapper parameter type (a generic var when subtyped)
  cl  : String        -- how the wrapper passes the arg to the prim
  cs  : List String   -- Inherits constraints introduced

-- A wrapper argument is either an ordinary (possibly subtyped) value, or a functional
-- interface that accepts an Idris function bridged to the SAM via `jlambda`.
data ArgPlan
  = Plain (String, Bool)   -- (concrete type, should-subtype?)
  | Lambda String String   -- (prim's marker param type, wrapper's function type)

isLambdaPlan : ArgPlan -> Bool
isLambdaPlan (Lambda _ _) = True
isLambdaPlan _            = False

mkSpec : Nat -> ArgPlan -> Spec
mkSpec i (Plain (concrete, subtyped)) =
  let an = "arg" ++ show i in
  if subtyped
    -- ascribe the upcast to the prim's concrete type: this both discharges the in-scope
    -- `Inherits` constraint and pins the prim's type variables to the wrapper's.
    then MkSpec concrete ("a" ++ show i)
               ("(the " ++ paren concrete ++ " (subtyping " ++ an ++ "))")
               ["Inherits a" ++ show i ++ " " ++ paren concrete]
    else MkSpec concrete concrete an []
mkSpec i (Lambda primTy fnTy) =
  -- pass an Idris function where a Java functional interface is expected; `jlambda`
  -- bridges it to the SAM at the JVM level (see `prim__javaLambda`).
  MkSpec primTy (paren fnTy) ("(jlambda arg" ++ show i ++ ")") []

-- (concrete type, should-subtype?) for a generic-signature argument
gShape : GType -> (String, Bool)
gShape (GVar k)    = (lowerName k, False)        -- a type variable: already most-general
gShape (GArr _)    = ("Object", False)
gShape (GP p)      = (idrisPrim p, False)
gShape GVoid       = ("()", False)
gShape (GCls n as) = if isBuiltinRef n then ("String", False)
                     else (renderG (GCls n as), True)

-- (concrete type, should-subtype?) for an erased descriptor argument
eShape : (String -> Nat) -> (Nat, JType) -> (String, Bool)
eShape ar (i, JPrim p)  = (idrisPrim p, False)
eShape ar (i, JArray _) = ("Object", False)
eShape ar (i, JRef _ n) = if isBuiltinRef n then ("String", False)
                          else (renderErased ar ("p" ++ show i ++ "_") (JRef False n), True)

--------------------------------------------------------------------------------
-- Source rendering
--------------------------------------------------------------------------------

--------------------------------------------------------------------------------
-- Nullability: a reference return that may be null is surfaced as `io (Maybe a)`
-- (the prim still returns the raw reference; the wrapper applies `nullableToMaybe`).
--------------------------------------------------------------------------------

-- Methods of well-known JDK interfaces that legitimately return null. Vanilla JDK bytecode
-- carries no @Nullable annotations, so these are recognised by (declaring interface, method
-- name) and matched against the class plus its reflected supertypes — so concrete subclasses
-- (HashMap, ArrayDeque, TreeSet, …) inherit the policy from Map / Queue / Deque / NavigableSet.
jdkNullableMethods : List (String, List String)
jdkNullableMethods =
  [ ("java/util/Map",         ["get", "put", "remove", "putIfAbsent", "replace"])
  , ("java/util/Queue",       ["poll", "peek"])
  , ("java/util/Deque",       ["poll", "peek", "pollFirst", "pollLast", "peekFirst", "peekLast"])
  , ("java/util/NavigableSet", ["ceiling", "floor", "higher", "lower", "pollFirst", "pollLast"])
  ]

isKnownNullable : ClassInfo -> MemberInfo -> Bool
isKnownNullable ci m = any matches (binary ci :: supers ci)
  where matches : String -> Bool
        matches owner = case lookup owner jdkNullableMethods of
          Just names => jname m `elem` names
          Nothing    => False

-- Only a reference-typed return can be null; primitives/void are never wrapped in Maybe.
isRefReturn : JType -> Bool
isRefReturn (JPrim _)  = False
isRefReturn (JRef _ _) = True
isRefReturn (JArray _) = True

--------------------------------------------------------------------------------
-- Purity: a method that only computes a value from immutable values is bound as a plain
-- function (`String -> Int -> Int -> String`) and not as an `io` action.
--
-- "Pure" in the Java annotations means "no side effects given the same heap": `List.size` is
-- @Pure for the Checker Framework. For Idris that is not enough, since the list can change
-- between two calls. So besides being marked pure, a method must take only immutable values
-- (receiver included) and return one. A method the user names in `jvmpure` skips that check.
--------------------------------------------------------------------------------

-- Classes whose instances never change. Their instance methods are pure, and so are their
-- static methods bar the few below.
jdkImmutableClasses : List String
jdkImmutableClasses =
  [ "java/lang/String", "java/lang/Boolean", "java/lang/Byte", "java/lang/Character"
  , "java/lang/Short", "java/lang/Integer", "java/lang/Long", "java/lang/Float"
  , "java/lang/Double", "java/math/BigInteger", "java/math/BigDecimal"
  ]

-- Classes with static methods only, all of them functions of their arguments bar the few below.
jdkPureStaticClasses : List String
jdkPureStaticClasses = ["java/lang/Math", "java/lang/StrictMath"]

-- Static methods of the classes above that read something other than their arguments: a system
-- property, the random number generator.
jdkImpureStatics : List (String, String)
jdkImpureStatics =
  [ ("java/lang/Integer", "getInteger"), ("java/lang/Long", "getLong")
  , ("java/lang/Boolean", "getBoolean"), ("java/lang/Math", "random")
  , ("java/lang/StrictMath", "random")
  ]

-- A value that cannot change after it is made, as far as this class's bindings can tell: a
-- primitive, one of the JDK classes above, or the class itself when it is annotated immutable.
isImmutableType : ClassInfo -> JType -> Bool
isImmutableType _  (JPrim PVoid) = False
isImmutableType _  (JPrim _)     = True
isImmutableType _  (JArray _)    = False
isImmutableType ci (JRef _ n)    = (n `elem` jdkImmutableClasses) || (immutable ci && n == binary ci)

isVoid : JType -> Bool
isVoid (JPrim PVoid) = True
isVoid _             = False

-- Whether the member is known to be free of side effects, before looking at its types.
marksPure : ClassInfo -> MemberInfo -> Bool
marksPure ci m = case kind m of
  Instance => pureAnn m || immutable ci || (binary ci `elem` jdkImmutableClasses)
  Static   => pureAnn m
                || (((binary ci `elem` jdkImmutableClasses) || (binary ci `elem` jdkPureStaticClasses))
                      && not ((binary ci, jname m) `elem` jdkImpureStatics))
  Ctor     => binary ci `elem` jdkImmutableClasses
  _        => False

isPureMember : ClassInfo -> MemberInfo -> Bool
isPureMember ci m =
  let callable = case kind m of Instance => True; Static => True; Ctor => True; _ => False in
  callable && not (isVoid (ret m))
    && (pureForced m
          || (marksPure ci m
                && all (isImmutableType ci) (ret m :: params m)
                && (not (isInstanceKind (kind m)) || isImmutableType ci (JRef False (binary ci)))))

||| Mark the members the user names as pure, each as `<class>.<member>` with the class's internal
||| name (`java/util/Optional.isPresent`). Every overload of the member is marked, inherited ones
||| included; nothing is checked, the user knows the method.
export
forcePure : List String -> ClassInfo -> ClassInfo
forcePure names ci = { members $= map mark } ci
  where
    mark : MemberInfo -> MemberInfo
    mark m = if (binary ci ++ "." ++ jname m) `elem` names then { pureForced := True } m else m

-- The parts of a wrapper that depend only on the member, not on the call name: shared by
-- `renderMember` (which adds the %foreign prim + body) and `renderMemberSig` (the
-- `--jvm-ffi-list` catalog, which shows only the signature line). Keeping this in one place
-- guarantees the catalog signatures match what generation actually emits.
record Wrapper where
  constructor MkWrapper
  allPlans : List ArgPlan
  specs    : List Spec
  retTy    : String       -- the prim's concrete return type
  wrapRet  : String       -- the wrapper's return type (retTy, or `Maybe retTy` when nullable)
  nullRet  : Bool         -- return surfaced as `io (Maybe a)`
  tyVars   : List String  -- explicitly-bound type vars (needed when an arg is a jlambda)
  tyBind   : String       -- the `{v : Type} -> ` prefix for those vars
  cons     : List String  -- the `=>` constraints (HasIO unless pure, + any Inherits)
  isPure   : Bool         -- bound as a plain function, no `io` (see `isPureMember`)

wrapperOf : (String -> Nat) -> (String -> Maybe FuncIface) -> ClassInfo -> MemberInfo -> Wrapper
wrapperOf ar fi ci m =
  let classVars = map lowerName (typeParams ci)
      -- e.g. "Java.Util.Map k v"; java/lang/String is the Idris builtin, as everywhere else
      recvTy    = if isBuiltinRef (binary ci) then "String"
                  else applyTy (qualName (binary ci)) classVars
      isInst    = isInstanceKind (kind m)
      -- a functional-interface argument accepts an Idris function (bridged by `jlambda`);
      -- any other reference falls back to the ordinary subtyping plan.
      gPlan : GType -> ArgPlan
      gPlan g = case maybe Nothing fi (gHead g) of
        Just info => Lambda (renderG g) (samFnType ar info (gArgs g))
        Nothing   => Plain (gShape g)
      ePlan : (Nat, JType) -> ArgPlan
      ePlan (i, t) = case maybe Nothing fi (jHead t) of
        -- only bridge via jlambda when the marker takes no type parameters; otherwise (a raw
        -- generic interface, no signature to thread) its params are undeterminable, so keep
        -- the ordinary subtyping plan and let the caller supply a built interface value.
        Just info => case jHead t of
                       Just n => if ar n == 0
                                   then Lambda (renderErased ar ("p" ++ show i ++ "_") t) (samFnType ar info [])
                                   else Plain (eShape ar (i, t))
                       Nothing => Plain (eShape ar (i, t))
        Nothing   => Plain (eShape ar (i, t))
      -- parameter plans from the generic signature when present, else the erased descriptor
      paramPlans : List ArgPlan
      paramPlans = case methodGTypes m of
        Just (ps, _) => map gPlan ps
        Nothing      => map ePlan (indexed (params m))
      -- The receiver is the class's own parameterised type (direct, not subtyped): this
      -- threads the type parameters cleanly from construction through use. Subtyping is
      -- still available on parameters and via an explicit `subtyping` upcast.
      allPlans  = (if isInst then [Plain (recvTy, False)] else []) ++ paramPlans
      specs     = map (\(i, p) => mkSpec i p) (indexed allPlans)
      retTy     = case methodGTypes m of
                    Just (_, r) => renderG r
                    Nothing     => renderErased ar "rt_" (ret m)
      -- A reference return flagged nullable (reflected @Nullable or curated JDK method) is
      -- surfaced as `io (Maybe a)`; the prim keeps the raw return and the wrapper unwraps null.
      nullableRet = isRefReturn (ret m) && (nullable m || isKnownNullable ci m)
      wrapRet   = if nullableRet then "Maybe " ++ paren retTy else retTy
      pureM     = isPureMember ci m
      cons      = (if pureM then [] else ["HasIO io"]) ++ concatMap cs specs
      -- `jlambda` passes the interface type as a *runtime* `Type`, so any type variable in
      -- it must be bound explicitly (and non-erased) — auto-bound implicits are inaccessible.
      methodVars = case methodGTypes m of
                     Just (ps, r) => concatMap gVars (r :: ps)
                     Nothing      => []
      tyVars    = if any isLambdaPlan allPlans then nub (classVars ++ methodVars) else []
      tyBind    = concatMap (\v => "{" ++ v ++ " : Type} -> ") tyVars
  in MkWrapper allPlans specs retTy wrapRet nullableRet tyVars tyBind cons pureM

-- the wrapper's type-signature line: `name : {vars} -> (constraints) => arg -> ... -> io ret`,
-- or `... -> ret` for a pure member
sigLine : String -> Wrapper -> String
sigLine nm w =
  nm ++ " : " ++ tyBind w
     ++ (if null (cons w) then "" else "(" ++ joinBy ", " (cons w) ++ ") => ")
     ++ joinBy " -> " (map sgT (specs w) ++ [if isPure w then wrapRet w else "io " ++ paren (wrapRet w)])

-- one member -> its %foreign prim + subtype-polymorphic wrapper (unindented).
-- `nm` is the (overload-shared) wrapper name; `prim` is the member's OWN prim name, which must be
-- unique within the class — overloads share `nm` but each needs a distinct prim, since two
-- overloads can erase to the same prim Idris type (e.g. StringBuilder.append's char[] vs Object
-- both → `StringBuilder -> Object -> PrimIO StringBuilder`), which would make a bare `prim__append`
-- call ambiguous. See `primNameOf`.
--
-- With `postfix` an instance member also gets a `(.nm)` twin, the name Idris looks up for
-- `receiver.nm`, so it can be called as `xs.size` / `xs.add x` like a record projection. The twin
-- repeats the wrapper's body rather than calling it: within an overload group `(.nm) = nm` would
-- be ambiguous, every overload sharing the name `nm`.
renderMember : (String -> Nat) -> (String -> Maybe FuncIface) -> ClassInfo -> (postfix : Bool)
            -> (nm : String) -> (prim : String) -> MemberInfo -> String
renderMember ar fi ci postfix nm prim m =
  let w         = wrapperOf ar fi ci m
      names     = countNames (length (allPlans w))
      lhsBinds  = concatMap (\v => " {" ++ v ++ "}") (tyVars w)
      lhsOf     = \n => n ++ lhsBinds ++ (if null names then "" else " " ++ joinBy " " names)
      lhs       = lhsOf nm
      dotNm     = "(." ++ nm ++ ")"
      isMethod  = case kind m of Instance => True; FieldGet False => True; _ => False
      callArgs  = map cl (specs w)
      rhs       = if null callArgs then prim else "(" ++ prim ++ " " ++ joinBy " " callArgs ++ ")"
      -- `nullableToMaybe : a -> Maybe a` (from Java.Lang infra) turns a possibly-null reference
      -- into `Nothing`/`Just`; mapped over the io action for a nullable return.
      ioBody    = (if nullRet w then "nullableToMaybe <$> primIO " else "primIO ") ++ rhs
      -- A pure member's prim is a plain foreign function. One without arguments would be a
      -- foreign constant, so that one keeps the `PrimIO` prim and is run once instead.
      purePrim  = isPure w && not (null (specs w))
      body      = if purePrim then (if nullRet w then "nullableToMaybe " ++ rhs else rhs)
                  else if isPure w then "unsafePerformIO (" ++ ioBody ++ ")"
                  else ioBody
  in joinBy "\n"
       [ "%foreign \"" ++ descriptor ci m ++ "\""
       , prim ++ " : " ++ joinBy " -> " (map prT (specs w)
                                           ++ [if purePrim then retTy w else "PrimIO " ++ paren (retTy w)])
       , "export %inline"
       , sigLine nm w
       , lhs ++ " = " ++ body
       ]
     ++ (if postfix && isMethod
           then "\nexport %inline\n" ++ sigLine dotNm w ++ "\n" ++ lhsOf dotNm ++ " = " ++ body
           else "")

-- one member -> just its wrapper signature (no prim/body), for the `--jvm-ffi-list` catalog.
renderMemberSig : (String -> Nat) -> (String -> Maybe FuncIface) -> ClassInfo -> (String, MemberInfo) -> String
renderMemberSig ar fi ci (nm, m) = sigLine nm (wrapperOf ar fi ci m)

-- `postfix name` says whether `receiver.name` appears in the user code, i.e. whether the member's
-- `(.name)` twin is wanted (see `renderMember`).
-- `keep cn name overloaded?` decides whether a member is emitted (demand-driven generation:
-- only members the user code references). The class's members are laid out into placements
-- (overloads pushed into sub-namespaces) over the FULL list first, so names stay stable
-- regardless of what is pruned, THEN filtered. An empty namespace (nothing kept) renders as ""
-- and is dropped by `renderModule`.
renderClass : (String -> Nat) -> (String -> Maybe FuncIface)
           -> (keep : (cn : String) -> (callName : String) -> (overloaded : Bool) -> Bool)
           -> (postfix : String -> Bool)
           -> ClassInfo -> String
renderClass ar fi keep postfix ci =
  let cn        = simpleType (binary ci)
      placed    = layout (members ci)
      -- a call name shared by >1 placement is an overloaded group (kept on a bare-name
      -- reference too, since the intended call site is the unqualified `member`).
      overloaded = \nm => length (filter (\pl => callName pl == nm) placed) > 1
      kept      = filter (\pl => keep cn (callName pl) (overloaded (callName pl))) placed
      renderOne = \pl => renderMember ar fi ci (postfix (callName pl)) (callName pl) (primNameOf pl) (minfo pl)
      bareMs    = filter (\pl => case subNs pl of Nothing => True;  _ => False) kept
      taggedMs  = filter (\pl => case subNs pl of Just _  => True;  _ => False) kept
      -- canonical/singleton members sit directly under the class namespace; each extra
      -- overload gets its own `namespace <Tag>` block (one member each).
      bareBlock = joinBy "\n\n" (map (indentBlock . renderOne) bareMs)
      tagBlock  = \pl => case subNs pl of
                    Just tag => indentBlock ("namespace " ++ tag ++ "\n" ++ indentBlock (renderOne pl))
                    Nothing  => ""
      bodyParts = (if null bareMs then [] else [bareBlock]) ++ map tagBlock taggedMs
  in if null kept then ""
     else "namespace " ++ cn ++ "\n" ++ joinBy "\n\n" bodyParts

-- A marker is either an opaque parameterised external type
-- (`data Map : Type -> Type -> Type where [external]`) or, for a functional interface, a
-- `Struct`-pair synonym that `jlambda` targets:
--   `Comparator a = (Struct "java/util/Comparator compare" [], Object -> Object -> Int)`
markerDecl : (String -> Nat) -> (String -> Maybe FuncIface) -> String -> String
markerDecl ar fi bin =
  let kind = joinBy " -> " (replicate (S (ar bin)) "Type")
  in case fi bin of
       Just info =>
         let vars = map (\j => "ty" ++ show j) (rangeN (ar bin))
             lhs  = applyTy (simpleType bin) vars
             fnTy = joinBy " -> " (map (renderErasedObj ar) (fiParams info)
                                   ++ [renderErasedObj ar (fiRet info)])
             body = "(Struct \"" ++ bin ++ " " ++ fiSam info ++ "\" [], " ++ fnTy ++ ")"
         in "public export %inline\n" ++ simpleType bin ++ " : " ++ kind ++ "\n"
              ++ lhs ++ " = " ++ body
       Nothing =>
         "public export\ndata " ++ simpleType bin ++ " : " ++ kind ++ " where [external]"

-- `Inherits (Child cv..) (Parent sv..)` instances from the reflected hierarchy, plus an
-- explicit `Inherits (Child cv..) Object`. The supertype's type vars are taken from the
-- class's (identity threading, correct for the common `Foo<E> implements Bar<E>` case).
inheritsInstances : (String -> Nat) -> ClassInfo -> List String
inheritsInstances ar ci =
  let cv       = map lowerName (typeParams ci)
      -- java/lang/String is the Idris `String`; the infra already has `Inherits String Object`
      builtin  = isBuiltinRef (binary ci)
      childTy  = if builtin then "String" else applyTy (qualName (binary ci)) cv
      objectSup = if builtin || binary ci == "java/lang/Object" then [] else ["java/lang/Object"]
      inst : String -> String
      inst s = let need    = ar s
                   svPool  = cv ++ map (\j => "x" ++ show j) (rangeN need)
                   superTy = applyTy (qualName s) (take need svPool)
               in "public export\nInherits " ++ paren childTy ++ " " ++ paren superTy ++ " where"
  in map inst (supers ci ++ objectSup)

-- The subtyping + lambda-bridging infrastructure, emitted once into Java.Lang (alongside
-- the Object marker). `prim__javaLambda` is matched by the backend on its unqualified name
-- (see ExtPrim.idr), so this self-contained copy drives `jlambda` for the generated world.
infraLines : List String
infraLines =
  [ "public export\ninterface Inherits child parent where\n  constructor MkInherits\n  export %inline\n  subtyping : child -> parent\n  subtyping = believe_me"
  , "public export\nInherits a a where"
  , "public export\nInherits String Object where"
  , "export\n%extern prim__javaLambda : (lambdaTy : Type) -> (intfTy : Type) -> (f : lambdaTy) -> intfTy"
  , "public export %inline\njlambda : {fTy : Type} -> (f : fTy) -> {intfTy : Type} -> intfTy\njlambda {fTy} f {intfTy} = prim__javaLambda fTy intfTy f"
  , "public export\n%foreign \"jvm:isNull(java/lang/Object boolean),java/util/Objects\"\nisNull : Object -> Bool"
  , "public export\nnullableToMaybe : a -> Maybe a\nnullableToMaybe value = if isNull (believe_me value) then Nothing else Just value"
  ]

-- reference-type binaries used by a class's signatures (excludes builtins). Includes
-- types that appear ONLY in generic signatures (e.g. Map$Entry inside Set<Map.Entry<K,V>>),
-- which the erased descriptor never mentions, so they still get a marker generated.
-- reference-type binaries a (possibly array) erased type names (excludes builtins)
jtypeRefs : JType -> List String
jtypeRefs (JRef _ n) = if isBuiltinRef n then [] else [n]
jtypeRefs (JArray t) = jtypeRefs t
jtypeRefs (JPrim _)  = []

-- reference-type binaries a functional interface's SAM signature names. Its `Struct`-pair
-- synonym spells them out (`Iterable ty0 = (..., Java.Util.Iterator Object)`), so they need
-- a marker and an import edge even when no imported class's members mention them.
fiRefs : FuncIface -> List String
fiRefs f = concatMap jtypeRefs (fiParams f) ++ jtypeRefs (fiRet f)

refsOf : ClassInfo -> List String
refsOf ci = concatMap memberRefs (members ci)
  where
    typeRef : JType -> List String
    typeRef = jtypeRefs
    gRef : GType -> List String
    gRef (GCls n as) = (if isBuiltinRef n then [] else [n]) ++ concatMap gRef as
    gRef (GArr t)    = gRef t
    gRef _           = []
    memberRefs : MemberInfo -> List String
    memberRefs m = concatMap typeRef (params m) ++ typeRef (ret m)
                ++ (case methodGTypes m of
                      Just (ps, r) => concatMap gRef (r :: ps)
                      Nothing      => [])

genHeader : String
genHeader = "-- @generated by `idris2 --jvm-ffi-import` from JVM classpath reflection.\n"
         ++ "-- Do not edit by hand; regenerate instead."

--------------------------------------------------------------------------------
-- Package import graph & cycle handling
--
-- One Idris module per Java package fails when the packages reference each other:
-- `java.lang.Iterable.iterator()` returns `java.util.Iterator` while `java.util`
-- types name `java.lang.Object`, so `Java.Lang` and `Java.Util` would import each
-- other — and Idris forbids cyclic module imports.
--
-- The JVM package graph is genuinely cyclic, so the cyclic packages must share one
-- compilation unit. We condense the import graph into strongly-connected components
-- (SCCs) and emit one module per SCC:
--   * a singleton SCC (no cycle) renders exactly as a plain per-package module;
--   * a multi-package SCC renders as a single *umbrella* module — module named after
--     the packages' common path prefix (e.g. `Java`), with each package's content in
--     a nested `namespace` (`namespace Lang`, `namespace Util`) so fully-qualified
--     names like `Java.Util.List` are unchanged — plus a thin re-export *stub* module
--     per package (`module Java.Util; import public Java`) so user `import Java.Util`
--     keeps resolving. The umbrella imports only packages outside its SCC, and an SCC
--     is closed under mutual reachability, so the condensed graph (and the stub
--     re-exports) stay acyclic.
--------------------------------------------------------------------------------

-- classes declared in `pkg` (every class binary is in `allBins`/`imported`, so this is
-- just the per-package partition of the reflected classes).
boundClassesOf : List ClassInfo -> String -> List ClassInfo
boundClassesOf classes pkg = filter (\ci => packageOf (binary ci) == pkg) classes

-- packages `pkg` references and hence must import (mirrors the emitted import set):
-- the `java/lang` seed (Object marker / infra) plus every referenced/super package.
importPkgsOf : List ClassInfo -> String -> List String
importPkgsOf classes pkg =
  let depPkgs = map packageOf (concatMap (\ci => refsOf ci ++ supers ci) (boundClassesOf classes pkg))
      -- a functional interface living in `pkg` is rendered there as a synonym naming its
      -- SAM's types, so their packages are imports of `pkg` too
      fiPkgs  = map packageOf (concatMap fiRefs
                  (filter (\f => packageOf (fiBinary f) == pkg) (concatMap funcIfaces classes)))
  in nub (filter (/= pkg) ("java/lang" :: depPkgs ++ fiPkgs))

-- longest common path-prefix (segment-wise) of the given packages, e.g.
-- [["java","util"],["java","lang"]] -> ["java"].
commonPrefixSegs : List (List String) -> List String
commonPrefixSegs []          = []
commonPrefixSegs (xs :: xss) = foldl lcp2 xs xss
  where lcp2 : List String -> List String -> List String
        lcp2 (a :: as) (b :: bs) = if a == b then a :: lcp2 as bs else []
        lcp2 _         _         = []

-- one closure step: current frontier plus everything it points at
reachStep : (String -> List String) -> List String -> List String
reachStep succ fs = nub (fs ++ concatMap succ fs)

-- transitive reachability from a node (incl. self), fuel-bounded for obvious termination
reachable : (String -> List String) -> Nat -> String -> List String
reachable succ fuel u = go fuel [u]
  where go : Nat -> List String -> List String
        go Z     fs = fs
        go (S k) fs = let fs' = reachStep succ fs
                      in if length fs' == length fs then fs else go k fs'

-- strongly-connected components of the package graph: `u` and `v` share a component iff
-- each reaches the other. The graph is tiny (a handful of packages), so the O(n^2)
-- mutual-reachability test is fine.
sccsOf : List String -> (String -> List String) -> List (List String)
sccsOf nodes succ = go nodes []
  where
    comp : String -> List String
    comp u = let ru = reachable succ (length nodes) u
             in filter (\v => u `elem` reachable succ (length nodes) v) ru
    go : List String -> List String -> List (List String)
    go []        _    = []
    go (u :: us) done = if u `elem` done then go us done
                                         else let c = comp u in c :: go us (done ++ c)

-- Per-package declaration sections (no module/import/namespace framing) — assembled by
-- `renderScc` into kind-grouped passes. Builtin-modeled types (`java.lang.String` -> Idris
-- `String`) are dropped throughout: `String` is reserved and the builtin stands in for it
-- (the `Inherits String Object` infra connects it). They still drive the import graph.
pkgBins : List String -> String -> List String
pkgBins allBins pkg = filter (\b => packageOf b == pkg && not (isBuiltinRef b)) allBins

-- opaque `data ... where [external]` markers (reference nothing else)
pkgDataMarkers : (String -> Nat) -> (String -> Maybe FuncIface) -> List String -> String -> List String
pkgDataMarkers ar fi allBins pkg =
  map (markerDecl ar fi) (filter (\b => case fi b of Nothing => True; _ => False) (pkgBins allBins pkg))

-- functional-interface `Struct`-pair synonyms (reference the opaque markers above)
pkgSynonyms : (String -> Nat) -> (String -> Maybe FuncIface) -> List String -> String -> List String
pkgSynonyms ar fi allBins pkg =
  map (markerDecl ar fi) (filter (\b => case fi b of Just _ => True; _ => False) (pkgBins allBins pkg))

pkgInstances : (String -> Nat) -> List ClassInfo -> String -> List String
pkgInstances ar classes pkg = concatMap (inheritsInstances ar) (boundClassesOf classes pkg)

pkgMethods : (String -> Nat) -> (String -> Maybe FuncIface)
          -> (keep : String -> String -> Bool -> Bool) -> (postfix : String -> Bool)
          -> List ClassInfo -> String -> List String
pkgMethods ar fi keep postfix classes pkg =
  -- unlike markers and instances, members are bound for a builtin class too (`String.length`)
  filter (/= "") (map (renderClass ar fi keep postfix) (boundClassesOf classes pkg))

-- render one SCC -> the umbrella module file plus a re-export stub per member package
-- (no stub for the member whose module name *is* the umbrella, e.g. the common-prefix package).
renderScc : (String -> Nat) -> (String -> Maybe FuncIface) -> (keep : String -> String -> Bool -> Bool)
         -> (postfix : String -> Bool)
         -> List ClassInfo -> List String -> (String -> List String) -> List String
         -> List (String, String)
renderScc ar fi keep postfix classes allBins importsOf members =
  let prefixSegs  = commonPrefixSegs (map (splitOn '/') members)
      prefixPkg   = joinBy "/" prefixSegs
      umbrella    = moduleName prefixPkg
      -- packages referenced from inside the SCC but living outside it (the condensed-graph
      -- edges); same-SCC references are internal namespaces, so they need no import.
      extImports  = nub (filter (\p => not (p `elem` members)) (concatMap importsOf members))
      binsHere    = filter (\b => packageOf b `elem` members) allBins
      -- functional-interface markers are `Struct`-pair synonyms, so pull in System.FFI.
      needsStruct = not (null (mapMaybe fi binsHere))
      -- Cross-package imports are `public`: the API surfaces other packages' types
      -- (`Java.Lang.Object`) and the `Inherits` instances, so importers can discharge them.
      importLines = map (\p => "import public " ++ moduleName p) extImports
                 ++ (if needsStruct then ["import public System.FFI"] else [])
      -- wrap one package's section lines in its `namespace <suffix-after-prefix>` (none for the
      -- prefix package itself, so a singleton SCC renders as a plain top-level module).
      wrapNs : String -> List String -> Maybe String
      wrapNs pkg ls =
        if null ls then Nothing
        else let body    = joinBy "\n\n" ls
                 remSegs = drop (length prefixSegs) (splitOn '/' pkg)
             in Just (if null remSegs
                        then body
                        else "namespace " ++ joinBy "." (map capitalize remSegs)
                               ++ "\n" ++ indentBlock body)
      pass : (String -> List String) -> List String
      pass extract = mapMaybe (\pkg => wrapNs pkg (extract pkg)) members
      -- Declarations are grouped into global passes so every cross-namespace reference is
      -- *backward*: all opaque markers precede the `Struct`-pair synonyms + infra, which precede
      -- the `Inherits` instances, which precede the methods. The package graph is cyclic, so no
      -- per-namespace ordering avoids forward references — but grouping by declaration kind does,
      -- and Idris reopens each `namespace` across passes. (`mutual` cannot fix forward references
      -- in interface-implementation headers, so it is not enough on its own.)
      bodyBlocks = pass (pkgDataMarkers ar fi allBins)
                ++ pass (\p => pkgSynonyms ar fi allBins p ++ (if p == "java/lang" then infraLines else []))
                ++ pass (pkgInstances ar classes)
                ++ pass (pkgMethods ar fi keep postfix classes)
      umbrellaSecs = [genHeader, "module " ++ umbrella]
                  ++ (if null importLines then [] else [joinBy "\n" importLines])
                  ++ bodyBlocks
      umbrellaFile = (modulePath prefixPkg ++ ".idr", joinBy "\n\n" umbrellaSecs ++ "\n")
      stubFor : String -> Maybe (String, String)
      stubFor pkg = if moduleName pkg == umbrella
                      then Nothing
                      else Just (modulePath pkg ++ ".idr",
                                 joinBy "\n\n"
                                   [genHeader, "module " ++ moduleName pkg, "import public " ++ umbrella]
                                   ++ "\n")
  in umbrellaFile :: mapMaybe stubFor members

--------------------------------------------------------------------------------
-- Demand-driven generation: scan user source for `Class.member` references
--------------------------------------------------------------------------------

isIdentChar : Char -> Bool
isIdentChar c = isAlpha c || isDigit c || c == '_' || c == '\''

-- maximal runs of identifier-or-dot characters, e.g. "ArrayList.add" / "Java.Util.List.size"
identRuns : String -> List String
identRuns s = filter (/= "") (go [] [] (unpack s))
  where go : List Char -> List String -> List Char -> List String
        go cur acc []        = reverse (pack (reverse cur) :: acc)
        go cur acc (c :: cs) =
          if isIdentChar c || c == '.'
            then go (c :: cur) acc cs
            else go [] (pack (reverse cur) :: acc) cs

adjacentPairs : List a -> List (a, a)
adjacentPairs (x :: y :: rest) = (x, y) :: adjacentPairs (y :: rest)
adjacentPairs _                = []

-- (qualifier, member) pairs in a dotted run: "Java.Util.ArrayList.new" yields
-- (Java,Util) (Util,ArrayList) (ArrayList,new); only the class-qualified ones are kept below.
runPairs : String -> List (String, String)
runPairs run = adjacentPairs (filter (/= "") (splitOn '.' run))

||| References to generated members appearing in a source string. Drives demand-driven generation.
||| Lexical and deliberately over-approximating (matches inside comments/strings too) — emitting a
||| spare member is harmless, whereas missing a referenced one would break the build.
|||
||| Two reference forms are collected, because overloaded members are called unqualified:
|||   * `qualified` — `(className, member)` pairs from `Class.member` runs (incl. `Java.Util.X.m`),
|||     restricted to the generated class simple names. Keeps a singleton (non-overloaded) member.
|||   * `bare` — the trailing identifier of every dotted run (so unqualified `add`, `Class.add`, and
|||     the escape-hatch `Class.Add2.add` all register `add`). Keeps an overloaded member group.
|||   * `postfix` — the `member` of a postfix call `receiver.member` (`xs.size`, `(f x).size`): a
|||     dotted component whose left neighbour is not a capitalised namespace component. Keeps the
|||     member, and emits its `(.member)` twin, in every generated class that has one, since the
|||     receiver's class is not known lexically.
public export
record ScanRefs where
  constructor MkScanRefs
  qualified : List (String, String)
  bare      : List String
  postfix   : List String

export
scanReferences : (classNames : List String) -> (src : String) -> ScanRefs
scanReferences classNames src =
  let runs  = identRuns src
      pairs = filter (\(q, _) => q `elem` classNames) (concatMap runPairs runs)
  in MkScanRefs (nub pairs) (nub (mapMaybe lastComp runs)) (nub (concatMap postfixOf runs))
  where lastComp : String -> Maybe String
        lastComp run = case reverse (filter (/= "") (splitOn '.' run)) of
                         []       => Nothing
                         (x :: _) => Just x
        startsWith : (Char -> Bool) -> String -> Bool
        startsWith p str = case unpack str of
                             (c :: _) => p c
                             []       => False
        -- `xs.size` and a leading-dot `.size` (after a closing bracket) are postfix calls;
        -- `ArrayList.size` is a namespaced name and `3.14` a literal.
        isPostfix : (String, String) -> Bool
        isPostfix (left, member) =
          startsWith (\c => isAlpha c || c == '_') member
            && (left == "" || startsWith (\c => isLower c || c == '_') left)
        postfixOf : String -> List String
        postfixOf run = map snd (filter isPostfix (adjacentPairs (splitOn '.' run)))

||| Render bindings for the given reflected classes. Returns `(relativeFilePath,
||| moduleSource)` pairs for the driver to write — normally one module per Java package,
||| but mutually-referencing packages (a cycle in the import graph) are merged into one
||| umbrella module plus re-export stubs (see `renderScc`).
|||
||| `refs` is the demand-driven member filter: `Just scan` emits only the members the user code
||| references — a singleton member on a qualified `Class.member` reference, an overloaded group
||| on a qualified OR bare-name reference, any member on a postfix `receiver.member` reference
||| (markers/`Inherits`/infra are always emitted); `Nothing` emits every member (the unfiltered,
||| whole-API form), each instance member with its `(.member)` twin.
export
renderAll : (refs : Maybe ScanRefs) -> List ClassInfo -> List (String, String)
renderAll refs classes =
  let imported  = map binary classes
      allFis    = concatMap funcIfaces classes
      allBins   = nub ("java/lang/Object" :: imported
                        ++ concatMap refsOf classes ++ concatMap supers classes
                        ++ concatMap fiRefs allFis)
      pkgs      = nub ("java/lang" :: map packageOf allBins)
      ar        = arityOf (arityTable classes)
      fi        = \n => find (\f => fiBinary f == n) allFis
      keep      = case refs of
                    Nothing => \_, _, _ => True
                    Just r  => \cn, nm, over =>
                                 ((cn, nm) `elem` qualified r) || (over && (nm `elem` bare r))
                                   || (nm `elem` postfix r)
      dotCalled = case refs of
                    Nothing => \_ => True
                    Just r  => \nm => nm `elem` postfix r
      importsOf = importPkgsOf classes
      comps     = sccsOf pkgs importsOf
      modules   = concatMap (renderScc ar fi keep dotCalled classes allBins importsOf) comps
      -- A requested class is importable by its own name as well (`import Java.Util.ArrayList`):
      -- a stub that re-exports its package module. Skipped if a package module has that path.
      -- A class whose name is escaped (`Integer_`) is importable by its Java name too: a
      -- reserved name is fine as part of a module name, so `import Java.Lang.Integer` works.
      taken     = map fst modules
      classStubs : ClassInfo -> List (String, String)
      classStubs ci =
        let pkg   = packageOf (binary ci)
            plain = sanitizeType (snd (splitBinary (binary ci)))
            names = nub (simpleType (binary ci) :: (if plain `elem` reservedTypeNames then [plain] else []))
            stub : String -> Maybe (String, String)
            stub  = \name =>
                      let path = modulePath pkg ++ "/" ++ name ++ ".idr" in
                      if path `elem` taken
                        then Nothing
                        else Just (path, joinBy "\n\n"
                                           [genHeader, "module " ++ moduleName pkg ++ "." ++ name,
                                            "import public " ++ moduleName pkg] ++ "\n")
        in if pkg == "" then [] else mapMaybe stub names
  in modules ++ concatMap classStubs classes

--------------------------------------------------------------------------------
-- Catalog (`--jvm-ffi-list`): the full callable surface of the requested classes as
-- signatures only — no prims, bodies, markers, or elaboration. This breaks the
-- chicken-and-egg of demand-driven generation: the user (or the IDE) can see what is
-- callable on a class *before* writing any reference for the importer to pick up.
--------------------------------------------------------------------------------

-- one class's members laid out as signature lines under its namespace (overloads in
-- arity-tagged sub-namespaces, exactly as `renderClass` places them — but unpruned).
renderClassSig : (String -> Nat) -> (String -> Maybe FuncIface) -> ClassInfo -> String
renderClassSig ar fi ci =
  let placed    = layout (members ci)
      sigOf     = \pl => renderMemberSig ar fi ci (callName pl, minfo pl)
      bareMs    = filter (\pl => case subNs pl of Nothing => True; _ => False) placed
      taggedMs  = filter (\pl => case subNs pl of Just _  => True; _ => False) placed
      bareBlock = joinBy "\n" (map (indentBlock . sigOf) bareMs)
      tagBlock  = \pl => case subNs pl of
                    Just tag => indentBlock ("namespace " ++ tag ++ "\n" ++ indentBlock (sigOf pl))
                    Nothing  => ""
      body      = joinBy "\n" ((if null bareMs then [] else [bareBlock]) ++ map tagBlock taggedMs)
      header    = "-- " ++ binary ci ++ "  (import " ++ moduleName (packageOf (binary ci)) ++ ")"
  in header ++ "\nnamespace " ++ simpleType (binary ci) ++ "\n" ++ body

||| Render a human-readable catalog of the FULL member surface of the given reflected classes:
||| each class's callable members as their Idris wrapper signatures (`renderMemberSig`), grouped
||| under the namespace they would be generated into. No markers/infra/prims/bodies and nothing
||| elaborated — this is for discovery, not compilation. Drives `--jvm-ffi-list`.
export
renderCatalog : List ClassInfo -> String
renderCatalog classes =
  let ar     = arityOf (arityTable classes)
      allFis = concatMap funcIfaces classes
      fi     = \n => find (\f => fiBinary f == n) allFis
  in joinBy "\n\n" (map (renderClassSig ar fi) classes)

--------------------------------------------------------------------------------
-- Parsing the reflector's line-protocol dump (see ClasspathReflector.java)
--------------------------------------------------------------------------------

-- one JVM type descriptor token: Z B C S I J F D V, L<name>;, [<type>
parseType : List Char -> Maybe (JType, List Char)
parseType ('Z' :: cs) = Just (JPrim PBool, cs)
parseType ('B' :: cs) = Just (JPrim PByte, cs)
parseType ('C' :: cs) = Just (JPrim PChar, cs)
parseType ('S' :: cs) = Just (JPrim PShort, cs)
parseType ('I' :: cs) = Just (JPrim PInt, cs)
parseType ('J' :: cs) = Just (JPrim PLong, cs)
parseType ('F' :: cs) = Just (JPrim PFloat, cs)
parseType ('D' :: cs) = Just (JPrim PDouble, cs)
parseType ('V' :: cs) = Just (JPrim PVoid, cs)
parseType ('L' :: cs) = let (nm, rest) = break (== ';') cs in
                        case rest of
                          (';' :: rest') => Just (JRef False (pack nm), rest')
                          _              => Nothing
parseType ('[' :: cs) = case parseType cs of
                          Just (t, rest) => Just (JArray t, rest)
                          Nothing        => Nothing
parseType _           = Nothing

parseParams : List Char -> Maybe (List JType, List Char)
parseParams (')' :: cs) = Just ([], cs)
parseParams cs          = case parseType cs of
                            Nothing        => Nothing
                            Just (t, rest) => case parseParams rest of
                                                Nothing          => Nothing
                                                Just (ts, rest') => Just (t :: ts, rest')

parseMethodDesc : String -> Maybe (List JType, JType)
parseMethodDesc s = case unpack s of
  ('(' :: cs) => case parseParams cs of
                   Nothing         => Nothing
                   Just (ps, rest) => case parseType rest of
                                        Just (r, _) => Just (ps, r)
                                        Nothing     => Nothing
  _ => Nothing

parseMemberLine : (binary : String) -> String -> Maybe MemberInfo
parseMemberLine bin line = case splitOn '|' line of
  ("M" :: name :: desc :: st :: th :: sig :: rest) => case parseMethodDesc desc of
    Nothing       => Nothing
    Just (ps, r)  =>
      let kindOf = if name == "<init>" then Ctor
                   else if st == "1" then Static else Instance
          -- the JVM ctor descriptor returns V; the jvm: form wants the class itself
          retOf  = if name == "<init>" then JRef False bin else r
          -- trailing nullable-return field (1 = the reflected @Nullable was present); a
          -- ctor never returns null. Older 6-field dumps (no field) default to not-null.
          nul    = name /= "<init>" && (case rest of ("1" :: _) => True; _ => False)
          -- an inherited method's line names its declaring supertype after the nullable field
          from   = case rest of (_ :: owner :: _) => owner; _ => ""
          -- then whether it is annotated as pure
          pur    = case rest of (_ :: _ :: "1" :: _) => True; _ => False
      in Just (MkMember name kindOf ps retOf (th == "1") sig nul from pur False)
  ["F", name, desc, st] => case parseType (unpack desc) of
    Just (t, _) => Just (MkMember name (FieldGet (st == "1")) [] t False "" False "" False False)
    Nothing     => Nothing
  _ => Nothing

-- small decimal parser (arities are tiny; avoid Cast String Nat for boot-safety)
parseNat : String -> Nat
parseNat s = foldl step 0 (unpack s)
  where digit : Char -> Nat
        digit c = case c of
                    '0' => 0; '1' => 1; '2' => 2; '3' => 3; '4' => 4
                    '5' => 5; '6' => 6; '7' => 7; '8' => 8; '9' => 9; _ => 0
        step : Nat -> Char -> Nat
        step acc c = acc * 10 + digit c

-- "X|<name>" (legacy) or "X|<name>|<arity>" — arity is the supertype's own generic-param count
parseSuperLine : String -> Maybe (String, Nat)
parseSuperLine line = case splitOn '|' line of
  ["X", n]     => Just (n, 0)
  ["X", n, ar] => Just (n, parseNat ar)
  _            => Nothing

-- "S|<binary>|<sam>|<samDescriptor>|<samGenSig>|<ifaceFormalParams>" — a referenced
-- functional interface and its single abstract method (for the jlambda binding).
parseSamLine : String -> Maybe FuncIface
parseSamLine line = case splitOn '|' line of
  ["S", bin, sam, desc, gsig, tps] => case parseMethodDesc desc of
    Just (ps, r) => Just (MkFuncIface bin sam ps r gsig (if tps == "" then [] else splitOn ',' tps))
    Nothing      => Nothing
  _ => Nothing

||| Parse one class's reflector dump into a `ClassInfo`, or `Left` with the message
||| (including the reflector's own `ERR|...` failures).
export
parseDump : String -> Either String ClassInfo
parseDump dump = case filter (/= "") (splitOn '\n' dump) of
  []           => Left "empty reflector output"
  (hdr :: rest) => case splitOn '|' hdr of
    ("ERR" :: msg)       => Left (joinBy "|" msg)
    ("C" :: bin :: flg :: tps :: more) => let superPairs = mapMaybe parseSuperLine rest in
                            Right (MkClass bin (flg == "1")
                                    (mapMaybe (parseMemberLine bin) rest)
                                    (map fst superPairs)
                                    superPairs
                                    (mapMaybe parseSamLine rest)
                                    (if tps == "" then [] else splitOn ',' tps)
                                    (more == ["1"]))
    _                    => Left ("unexpected reflector header: " ++ hdr)
