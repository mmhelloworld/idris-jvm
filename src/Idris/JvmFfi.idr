||| Build-driven JVM FFI binding generation.
|||
||| The classes a project imports from the JVM are reflected off the project classpath, rendered
||| as Idris binding modules (`Compiler.Jvm.FfiGen`), compiled to TTCs under
||| `<build dir>/jvm-ffi`, and that directory is put on the import search path. User code then
||| imports them like any installed package module (`import Java.Util`), and the source tree is
||| left untouched.
|||
||| A class is requested by importing it, `import Java.Util.ArrayList`: an import that is not an
||| Idris module but names a class on the classpath. `jvmimports` in the package file and
||| `--jvm-ffi-import` on the command line request classes as well. This lives outside `Idris.SetOptions` because compiling the generated
||| modules needs `Idris.ModTree`.
module Idris.JvmFfi

import Compiler.Jvm.Reflection

import Core.Context
import Core.Core
import Core.Directory
import Core.Name.Namespace
import Core.Options

import Idris.CommandLine
import Idris.ModTree
import Idris.REPL.Opts
import Idris.Syntax

import Data.List
import Data.List1
import Data.Maybe
import Data.String

import Libraries.Utils.Path

import System.Directory
import System.File

%default covering

-- Directory portion of a file path (everything up to the last '/'), or "." if none.
dirOf : String -> String
dirOf p = case break (== '/') (reverse (unpack p)) of
            (_, '/' :: dir) => pack (reverse dir)
            _               => "."

listDirOrEmpty : String -> IO (List String)
listDirOrEmpty dir = either (const []) id <$> listDir dir

-- Recursively collect every `.idr` source path under `dir`. A leaf (file) lists as empty via
-- `listDirOrEmpty`, so we recurse into anything that is not itself an `.idr` file.
gatherIdrSources : String -> IO (List String)
gatherIdrSources dir
    = do entries <- listDirOrEmpty dir
         concat <$> traverse visit entries
  where
    visit : String -> IO (List String)
    visit entry = let path = dir </> entry in
                  if extension entry == Just "idr"
                     then pure [path]
                     else gatherIdrSources path

||| The classes named by every `--jvm-ffi-import` option.
export
jvmFfiImportsOf : List CLOpt -> List String
jvmFfiImportsOf = concatMap classes
  where
    classes : CLOpt -> List String
    classes (JvmFfiImport cs) = cs
    classes _ = []

||| Source files to scan for `Class.member` references when no package file drives the build:
||| the entry files named on the command line plus every `.idr` under their directories (so
||| references in helper modules are seen too); with no entry file, everything under the source
||| directory.
export
jvmFfiScanSources : (sourceDir : Maybe String) -> List CLOpt -> IO (List String)
jvmFfiScanSources sourceDir opts
    = do let inputs = mapMaybe (\o => case o of InputFile f => Just f; _ => Nothing) opts
         let dirs = nub (if null inputs then [fromMaybe "." sourceDir] else map dirOf inputs)
         walked <- concat <$> traverse gatherIdrSources dirs
         pure (nub (inputs ++ walked))

-- Generated sources and their TTCs live under the build directory, never in the source tree.
jvmFfiDirName : String
jvmFfiDirName = "jvm-ffi"

jvmFfiDir : {auto c : Ref Ctxt Defs} -> Core String
jvmFfiDir = do d <- getDirs
               pure (build_dir d </> jvmFfiDirName)

-- Write a generated module, but only when its contents changed: the TTC's timestamp then stays
-- newer than the source and `buildAll` skips the module, which keeps repeated loads (every IDE
-- `:load`, every REPL start) cheap.
writeBindingModule : {auto c : Ref Ctxt Defs} -> (root : String) -> (String, String) -> Core String
writeBindingModule root (relPath, contents)
    = do let path = root </> relPath
         ensureDirectoryExists (dirOf path)
         existing <- coreLift (readFile path)
         let unchanged = case existing of
                           Right current => current == contents
                           Left _ => False
         unless unchanged $ do
           Right () <- coreLift (writeFile path contents)
             | Left err => throw (FileErr path err)
           pure ()
         pure path

||| Put the generated bindings' TTC directory on the import search path. Registered even when
||| nothing is generated yet: a long-lived ide-mode process must pick up bindings generated later
||| by the IDE (which re-runs the compiler and then `:load-file`s) without a restart.
export
registerJvmFfiSearchDir : {auto c : Ref Ctxt Defs} -> Core ()
registerJvmFfiSearchDir = do ffiRoot <- jvmFfiDir
                             addExtraDir (ffiRoot </> "ttc")

-- A generated module is found last: a source with its name under the source directory, or a
-- checked module earlier on the search path (typically left in the build directory by bindings
-- that were once written into the source tree), is loaded in its place and has other members.
-- Nothing here can tell whether that is intended, so say it; stderr, as stdout may be the
-- ide-mode channel.
warnIfShadowed : {auto c : Ref Ctxt Defs} -> (relPath : String) -> Core ()
warnIfShadowed relPath
    = do let modName = pack (map (\c => if c == '/' then '.' else c) (unpack (dropExt relPath)))
         let ns = nsAsModuleIdent (mkNamespace modName)
         source <- catch (Just <$> nsToSource EmptyFC ns) (\_ => pure Nothing)
         prefixes <- ttcSearchPrefixes
         checked <- nsToPathIn (takeWhile (\p => not (jvmFfiDirName `isInfixOf` p)) prefixes) EmptyFC ns
         let shadow = case (source, checked) of
                        (Just f, _)        => Just f
                        (Nothing, Right f) => Just f
                        _                  => Nothing
         whenJust shadow $ \f =>
           coreLift $ ignore $ fPutStrLn stderr
             ("Warning: the generated JVM bindings module " ++ modName ++ " is shadowed by " ++ f
                ++ ", which is used instead and may lack members. Delete it to use the generated bindings.")
  where
    dropExt : String -> String
    dropExt f = if ".idr" `isSuffixOf` f then substr 0 (length f `minus` 4) f else f

-- The module names a source imports. Lexical, like the reference scan: a line that starts with
-- `import`, an optional `public`, then the name (an `as` clause is ignored).
importedModules : String -> List String
importedModules src = mapMaybe moduleOf (lines src)
  where
    moduleOf : String -> Maybe String
    moduleOf l = case words l of
                   ("import" :: "public" :: m :: _) => Just m
                   ("import" :: m :: _)             => if "import" `isPrefixOf` l then Just m else Nothing
                   _                                => Nothing

-- Whether `modName` is an Idris module: a source under the source directory, or a checked
-- module on the search path. With `generated = False` the bindings generated earlier do not
-- count, so that a class import keeps naming its class on every run.
isIdrisModule : {auto c : Ref Ctxt Defs} -> (generated : Bool) -> String -> Core Bool
isIdrisModule generated modName
    = do let ns = nsAsModuleIdent (mkNamespace modName)
         inSource <- catch (do ignore (nsToSource EmptyFC ns); pure True) (\_ => pure False)
         if inSource then pure True else do
           prefixes <- ttcSearchPrefixes
           let searched = if generated then prefixes
                          else filter (\p => not (jvmFfiDirName `isInfixOf` p)) prefixes
           Right _ <- nsToPathIn searched EmptyFC ns
             | Left _ => pure False
           pure True

-- The classes requested by importing them: every import that is not an Idris module and names
-- a class on the classpath. An import that is neither is remembered with the class looked for,
-- for the module-not-found error it is about to cause.
importedClasses : {auto c : Ref Ctxt Defs} ->
                  {auto o : Ref ROpts REPLOpts} ->
                  (classpath : String) -> (modules : List String) -> Core (List ClassInfo)
importedClasses cp modules
    = do update ROpts { jvmFfiNotFound := [] }
         found <- for (filter (not . null . classCandidates) modules) $ \m =>
                    if !(isIdrisModule False m) then pure Nothing else do
                      Nothing <- firstReflected (classCandidates m)
                        | found => pure found
                      whenJust (head' (classCandidates m)) $ \cn =>
                        update ROpts { jvmFfiNotFound $= ((m, cn) ::) }
                      pure Nothing
         pure (catMaybes found)
  where
    firstReflected : List String -> Core (Maybe ClassInfo)
    firstReflected [] = pure Nothing
    firstReflected (cn :: cns)
        = do Right ci <- coreLift (reflectClass cp cn)
               | Left _ => firstReflected cns
             pure (Just ci)

||| Reflect the requested classes off the session's JVM classpath, render their binding modules
||| for the members referenced from `scanSources` (demand-driven: markers, `Inherits` and the
||| `Java.Lang` infra are always emitted, member bindings only when referenced), compile them
||| under `<build dir>/jvm-ffi` and make them importable. The requested classes are `classes`
||| plus every class a scanned source imports by name. A no-op when there are none.
export
generateJvmFfiBindings : {auto c : Ref Ctxt Defs} ->
                         {auto s : Ref Syn SyntaxInfo} ->
                         {auto o : Ref ROpts REPLOpts} ->
                         (classes : List String) -> (scanSources : List String) -> Core ()
generateJvmFfiBindings classes scanSources
    = do update ROpts { jvmFfiRequest := Just (classes, scanSources) }
         cp <- jvmClasspath <$> getSession
         pureMembers <- jvmPure <$> getSession
         contents <- for scanSources $ \f => do
                       Right src <- coreLift (readFile f)
                         | Left _ => pure ""
                       pure src
         named <- for (nub classes) $ \cn => do
                    Right ci <- coreLift (reflectClass cp cn)
                      | Left err => throw (UserError ("JVM FFI import failed for " ++ cn ++ ": " ++ err))
                    pure ci
         let namedModules = map (classModuleName . binary) named
         imported <- importedClasses cp
                       (filter (\m => not (m `elem` namedModules)) (nub (concatMap importedModules contents)))
         let infos = map (forcePure pureMembers) (nubBy (\a, b => binary a == binary b) (named ++ imported))
         let False = null infos
           | True => update ROpts { jvmFfiGenerated := Nothing }
         let classNames = map (\ci => simpleType (binary ci)) infos
         let scans = map (scanReferences classNames) contents
         let refs = MkScanRefs (nub (concatMap qualified scans)) (nub (concatMap bare scans))
                               (nub (concatMap postfix scans))
         update ROpts { jvmFfiGenerated :=
                          Just (MkJvmFfiGenerated (map (classModuleName . binary) infos)
                                                  (nub (concatMap memberNames infos))
                                                  (qualified refs) (bare refs) (postfix refs)) }
         ffiRoot <- jvmFfiDir
         let srcRoot = ffiRoot </> "src"
         let rendered = renderAll (Just refs) infos
         -- on the search path first, so that "found before it" means something below
         registerJvmFfiSearchDir
         traverse_ (warnIfShadowed . fst) rendered
         paths <- traverse (writeBindingModule srcRoot) rendered
         -- Compile the generated modules as their own little source tree: `ctxtPathToNS` derives
         -- module names relative to the source dir and TTCs land in `<build dir>/ttc/<version>`,
         -- so point both at the jvm-ffi dir for the duration and restore afterwards.
         dirs <- getDirs
         setSourceDir (Just srcRoot)
         setBuildDir ffiRoot
         -- Build silently: this is an internal step, and in ide-mode the "Building Java.Util"
         -- progress lines would otherwise go out as protocol messages (even before the greeting
         -- when the package file is applied at startup). Errors still surface as exceptions.
         output <- getOutput
         setOutput (REPL NoneLvl)
         errs <- buildAll paths
         setOutput output
         setSourceDir (source_dir dirs)
         setBuildDir (build_dir dirs)
         let [] = errs
           | (err :: _) => throw err
         registerJvmFfiSearchDir

||| Before `file` is loaded in a running session (REPL, ide-mode): when it imports a module that
||| does not exist yet but may name a JVM class, generate the bindings again with that file
||| scanned too. Costs nothing while every import resolves. A failure is a warning: the import
||| then reports itself when the file loads.
export
refreshJvmFfiBindings : {auto c : Ref Ctxt Defs} ->
                        {auto s : Ref Syn SyntaxInfo} ->
                        {auto o : Ref ROpts REPLOpts} ->
                        (file : String) -> Core ()
refreshJvmFfiBindings file
    = do Just (classes, sources) <- jvmFfiRequest <$> get ROpts
           | Nothing => pure ()
         Right src <- coreLift (readFile file)
           | Left _ => pure ()
         let candidates = filter (not . null . classCandidates) (nub (importedModules src))
         missing <- filterM (\m => not <$> isIdrisModule True m) candidates
         -- A member of a bound class that no source referred to when the bindings were generated
         -- is not in them either (generation is demand-driven), so a new reference counts too.
         generated <- jvmFfiGenerated <$> get ROpts
         let newMember = case generated of
               Nothing => False
               Just g =>
                 let simpleNames = map (\m => last (Data.String.split (== '.') m)) g.classModules
                     here = scanReferences simpleNames src
                     unseen : List String -> List String -> Bool
                     unseen seen = any (\r => (r `elem` g.memberNames) && not (r `elem` seen))
                 in any (\r => not (r `elem` g.qualifiedRefs)) here.qualified
                      || unseen g.bareRefs here.bare
                      || unseen g.postfixRefs here.postfix
         unless (null missing && not newMember) $
           catch (generateJvmFfiBindings classes (nub (file :: sources)))
                 (\err => coreLift $ ignore $ fPutStrLn stderr
                             ("Warning: JVM FFI bindings not generated: " ++ show err))

||| Reflect the named JVM classes and print their callable member catalog (signatures only) to
||| stdout. Unlike binding generation this elaborates nothing — it is a discovery aid (and the
||| data source for IDE completion) so a member can be found *before* it is referenced, breaking
||| the demand-driven importer's chicken-and-egg.
export
generateJvmFfiCatalog : {auto c : Ref Ctxt Defs} -> List String -> Core ()
generateJvmFfiCatalog classes
    = do cp <- jvmClasspath <$> getSession
         infos <- for classes $ \cn => do
                    Right ci <- coreLift (reflectClass cp cn)
                      | Left err => throw (UserError ("JVM FFI list failed for " ++ cn ++ ": " ++ err))
                    pure ci
         pureMembers <- jvmPure <$> getSession
         coreLift $ putStrLn (renderCatalog (map (forcePure pureMembers) infos))
