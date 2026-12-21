module Compiler.Jvm.Optimizer

import Algebra
import Compiler.Common
import Compiler.CompileExpr
import Compiler.Inline
import Compiler.TailRec

import Control.Monad.Reader
import Control.Monad.State

import Compiler.Common
import Core.Case.CaseTree
import Core.CompileExpr
import Core.Context
import Core.Core
import Core.Name
import Core.Reflect
import Core.TT
import Core.TT.Primitive
import Core.Env

import Idris.Pretty.Annotations
import Idris.Syntax
import Idris.Resugar
import Idris.Doc.String

import Data.SortedMap
import Libraries.Data.NatSet
import Data.SortedSet
import Data.List
import Data.List.Lazy
import Data.Maybe
import Data.String
import Data.Vect
import Debug.Trace

import Compiler.Jvm.Asm
import Compiler.Jvm.ExtPrim
import Compiler.Jvm.Foreign
import Compiler.Jvm.InferredType
import Compiler.Jvm.Jname
import Compiler.Jvm.ShowUtil

%hide Core.Name.Scoped.Scope
%hide Compiler.TailRec.Function.fc
%hide Compiler.TailRec.TcFunction.fc
%hide Libraries.Text.PrettyPrint.Prettyprinter.Util.words

namespace InferredPrimType
  export
  getInferredType : PrimType -> InferredType
  getInferredType Bits64Type = ILong
  getInferredType Int64Type = ILong
  -- Integer values are Long-when-fits / BigInteger-otherwise, typed Object
  getInferredType IntegerType = inferredObjectType
  getInferredType DoubleType = IDouble
  getInferredType StringType = inferredStringType
  getInferredType CharType = IChar
  getInferredType _ = IInt

export
getFArgs : {auto stateRef: Ref AsmState AsmState} -> NamedCExp -> Core (List (NamedCExp, NamedCExp))
getFArgs (NmCon fc _ _ (Just 0) _) = pure []
getFArgs (NmCon fc _ _ (Just 1) [ty, val, rest]) = pure $ (ty, val) :: !(getFArgs rest)
getFArgs arg = throw (GenericMsg (getFC arg) ("Badly formed jvm call argument list " ++ show arg))

getLineNumbers : FilePos -> FilePos -> (Int, Int)
getLineNumbers (lineStart, _) (lineEnd, colEnd) =
    (lineStart + 1, if colEnd == 1 then lineEnd else lineEnd + 1)

getFileName : OriginDesc -> String
getFileName (PhysicalIdrSrc moduleIdent) = case unsafeUnfoldModuleIdent moduleIdent of
  (moduleName :: _) => moduleName ++ ".idr"
  _ => "(unknown-source)"
getFileName (PhysicalPkgSrc fname) = fname
getFileName (Virtual Interactive) = "(Interactive)"

getSourceLocationFromOriginDesc : OriginDesc -> FilePos -> FilePos -> (String, Int, Int)
getSourceLocationFromOriginDesc originDesc startPos endPos = (getFileName originDesc, getLineNumbers startPos endPos)

export
getSourceLocation : NamedCExp -> (String, Int, Int)
getSourceLocation expr = case getFC expr of
    EmptyFC => case expr of
        (NmExtPrim _ _ (arg :: args)) => getSourceLocation arg
        (NmOp _ _ (arg :: _)) => getSourceLocation arg
        -- Line 0 = no source location: addLineNumber skips it, so generated
        -- code doesn't masquerade as line 1 of Main.idr in debuggers.
        _ => ("Main.idr", 0, 0)
    (MkVirtualFC originDesc startPos endPos) => getSourceLocationFromOriginDesc originDesc startPos endPos
    (MkFC originDesc startPos endPos) => getSourceLocationFromOriginDesc originDesc startPos endPos

export
getSourceLocationFromFc : FC -> (String, Int, Int)
getSourceLocationFromFc EmptyFC = ("Main.idr", 0, 0)
getSourceLocationFromFc (MkVirtualFC originDesc startPos endPos) =
    getSourceLocationFromOriginDesc originDesc startPos endPos
getSourceLocationFromFc (MkFC originDesc startPos endPos) =
    getSourceLocationFromOriginDesc originDesc startPos endPos

||| The file whose lines may appear in the current function's method: derived
||| from the class name the same way the assembler derives the class's
||| SourceFile attribute (`M_Data/M_Helper` -> `Helper.idr`). Empty when the
||| class has no module file (generated classes).
export
functionSourceFile : {auto stateRef: Ref AsmState AsmState} -> Core String
functionSourceFile = do
    functionClassName <- getClassName
    let leaf = simpleClassName functionClassName
    pure $ if indexOf leaf (cast '$') >= 0 || leaf == "JvmMain"
        then ""
        else (if "M_" `isPrefixOf` leaf then substr 2 (length leaf) leaf else leaf) ++ ".idr"

export
linesInFile : String -> FC -> Maybe (Int, Int)
linesInFile fileName (MkFC originDesc startPos endPos) =
    let (file, lineStart, lineEnd) = getSourceLocationFromOriginDesc originDesc startPos endPos
    in if file == fileName then Just (lineStart, lineEnd) else Nothing
linesInFile fileName (MkVirtualFC originDesc startPos endPos) =
    linesInFile fileName (MkFC originDesc startPos endPos)
linesInFile _ EmptyFC = Nothing

mutual
    ||| Pre-order search for the first source location belonging to the given
    ||| file: the root's own location when it is in-file, else the nearest
    ||| descendant's. Inlining substitutes cross-module bodies (carrying their
    ||| original foreign FCs) around the in-file argument expressions, so an
    ||| expression whose root FC is foreign or empty — e.g. a clause body that
    ||| is just inlined Prelude arithmetic over the clause's pattern variables
    ||| — usually still has in-file locations right below the root.
    findLinesInFile : String -> NamedCExp -> Maybe (Int, Int)
    findLinesInFile fileName expr = linesInFile fileName (getFC expr) <|> descend expr where
        first : List NamedCExp -> Maybe (Int, Int)
        first = foldr (\e, acc => findLinesInFile fileName e <|> acc) Nothing

        descend : NamedCExp -> Maybe (Int, Int)
        descend (NmLam _ _ sc) = findLinesInFile fileName sc
        descend (NmLet _ _ value sc) = first [value, sc]
        descend (NmApp _ f args) = first (f :: args)
        descend (NmCon _ _ _ _ args) = first args
        descend (NmOp _ _ args) = first (toList args)
        descend (NmExtPrim _ _ args) = first args
        descend (NmForce _ _ sc) = findLinesInFile fileName sc
        descend (NmDelay _ _ sc) = findLinesInFile fileName sc
        descend (NmConCase _ sc alts def) =
            first (sc :: (conAltBody <$> alts)) <|> (def >>= findLinesInFile fileName)
        descend (NmConstCase _ sc alts def) =
            first (sc :: (constAltBody <$> alts)) <|> (def >>= findLinesInFile fileName)
        descend _ = Nothing

    conAltBody : NamedConAlt -> NamedCExp
    conAltBody (MkNConAlt _ _ _ _ body) = body

    constAltBody : NamedConstAlt -> NamedCExp
    constAltBody (MkNConstAlt _ body) = body

||| Scope line numbers for an expression: the first location in it that
||| belongs to the function's own source file, else the line-0 sentinel that
||| `addLineNumber` drops. A method's LineNumberTable is interpreted against
||| its class's single SourceFile, so lines of cross-module inlined code would
||| send debuggers to arbitrary positions in the wrong file (e.g. a Prelude
||| line number far beyond the end of a short Main.idr).
||| Render an expression as a tree of node kinds with each node's FC —
||| debug-info work needs to see where source locations survive or vanish
||| in the compiled tree. Printed for scope creation under IDRIS_JVM_DEBUG.
export
showFcTree : Nat -> NamedCExp -> String
showFcTree depth expr =
    let indent = pack (replicate (2 * depth) ' ')
        node = indent ++ nodeName expr ++ " @ " ++ show (getFC expr)
        children = case expr of
            NmLam _ _ sc => [sc]
            NmLet _ _ v sc => [v, sc]
            NmApp _ f args => f :: args
            NmCon _ _ _ _ args => args
            NmOp _ _ args => toList args
            NmExtPrim _ _ args => args
            NmForce _ _ sc => [sc]
            NmDelay _ _ sc => [sc]
            NmConCase _ sc alts def => sc :: ((\(MkNConAlt _ _ _ _ b) => b) <$> alts) ++ toList def
            NmConstCase _ sc alts def => sc :: ((\(MkNConstAlt _ b) => b) <$> alts) ++ toList def
            _ => []
    in fastConcat (node :: "\n" :: ((showFcTree (S depth)) <$> children))
  where
    nodeName : NamedCExp -> String
    nodeName (NmLocal _ n) = "NmLocal " ++ show n
    nodeName (NmRef _ n) = "NmRef " ++ show n
    nodeName (NmLam _ n _) = "NmLam " ++ show n
    nodeName (NmLet _ n _ _) = "NmLet " ++ show n
    nodeName (NmApp _ _ _) = "NmApp"
    nodeName (NmCon _ n _ _ _) = "NmCon " ++ show n
    nodeName (NmOp _ op _) = "NmOp " ++ show op
    nodeName (NmExtPrim _ n _) = "NmExtPrim " ++ show n
    nodeName (NmForce _ _ _) = "NmForce"
    nodeName (NmDelay _ _ _) = "NmDelay"
    nodeName (NmConCase _ _ _ _) = "NmConCase"
    nodeName (NmConstCase _ _ _ _) = "NmConstCase"
    nodeName (NmPrimVal _ c) = "NmPrimVal " ++ show c
    nodeName (NmErased _) = "NmErased"
    nodeName (NmCrash _ m) = "NmCrash " ++ m

export
getScopeLines : {auto stateRef: Ref AsmState AsmState} -> NamedCExp -> Core (Int, Int)
getScopeLines expr = do
    jname <- getRootMethodName
    when (shouldDebugFunction jname) $
        coreLift $ putStrLn ("getScopeLines:\n" ++ showFcTree 0 expr)
    functionFile <- functionSourceFile
    if functionFile == ""
        then pure $ let (_, lineStart, lineEnd) = getSourceLocation expr in (lineStart, lineEnd)
        else pure $ fromMaybe (0, 0) (findLinesInFile functionFile expr)

mutual
    export
    used : String -> NamedCExp -> Bool
    used n (NmLocal fc var) = n == jvmSimpleName var
    used n (NmRef _ _) = False
    used n (NmLam _ param sc) = n == jvmSimpleName param || used n sc
    used n (NmLet _ var value sc) = n == jvmSimpleName var || used n value || used n sc
    used n (NmApp _ f args) = used n f || any (used n) args
    used n (NmCon _ _ _ _ args) = any (used n) args
    used n (NmOp _ _ args) = any (used n) $ toList args
    used n (NmExtPrim _ _ args) = any (used n) args
    used n (NmForce _ _ t) = used n t
    used n (NmDelay _ _ t) = used n t
    used n (NmConCase _ sc alts def)
        = used n sc || any (usedCon n) alts
              || maybe False (used n) def
    used n (NmConstCase _ sc alts def)
        = used n sc || any (usedConst n) alts
              || maybe False (used n) def
    used n _ = False

    usedCon : String -> NamedConAlt -> Bool
    usedCon n (MkNConAlt _ _ _ _ sc) = used n sc

    usedConst : String -> NamedConstAlt -> Bool
    usedConst n (MkNConstAlt _ sc) = used n sc

export
extractedMethodArgumentName : Name
extractedMethodArgumentName = UN (Basic "$jvm$arg")

%inline
maxCasesInMethod : Int
maxCasesInMethod = 5

appliedLambdaSwitchIndicator : FC
appliedLambdaSwitchIndicator = MkFC (PhysicalPkgSrc "$jvmAppliedLambdaSwitch$") (0, 0) (0, 0)

appliedLambdaLetIndicator : FC
appliedLambdaLetIndicator = MkFC (PhysicalPkgSrc "$jvmAppliedLambdaLet$") (0, 0) (0, 0)

data AppliedLambdaType = AppliedLambdaSwitch | AppliedLambdaLet | AppliedLambdaUnknown

Eq AppliedLambdaType where
    AppliedLambdaSwitch == AppliedLambdaSwitch = True
    AppliedLambdaLet == AppliedLambdaLet = True
    AppliedLambdaUnknown == AppliedLambdaUnknown = True
    _ == _ = False

getAppliedLambdaType : FC -> AppliedLambdaType
getAppliedLambdaType fc =
    if fc == appliedLambdaSwitchIndicator then AppliedLambdaSwitch
    else if fc == appliedLambdaLetIndicator then AppliedLambdaLet
    else AppliedLambdaUnknown

export
appendToJvmName : String -> Jname -> Name
appendToJvmName suffix jname =
  let className = replace (className jname) '/' '.'
  in NS (mkNamespace className) (UN $ Basic (methodName jname ++ suffix))

export
extractedFunctionLabel : String
extractedFunctionLabel = "$idrisjvm$extr"

record SplitFunctionState where
  constructor MkSplitFunctionState
  caseCount: Int
  functionName: Jname
  functionIndex: Int
  variables : List Name
  functions: List TailRec.Function

mutual
    -- This is to extract `switch` cases and `let` expressions in non-tail positions into a separate function
    -- as they cannot be compiled as expressions with JVM switch or variable assignment.
    -- The extracted function will have the switch cases `return` values directly.
    -- This will also extract cases into new function if there are more than 5 cases to avoid JVM's method being too
    -- large error.
    goSplitFunction : (isTailPosition: Bool) -> NamedCExp -> State SplitFunctionState NamedCExp
    goSplitFunction False (NmLet fc var value sc) = do
        let extractedMethodArgumentVarName = extractedMethodArgumentName
        let extractedMethodArgumentVar = NmLocal fc extractedMethodArgumentVarName
        liftedValue <- goSplitFunction False value
        let vars = variables !get
        modify {variables $= (var::)}
        liftedSc <- goSplitFunction True sc
        let body = NmLet fc var extractedMethodArgumentVar liftedSc
        modify {variables := vars} -- Reset variables as we exit scope
        pure $ NmApp appliedLambdaLetIndicator (NmLam fc extractedMethodArgumentVarName body) [liftedValue]
    goSplitFunction True (NmLet fc var value sc) = do
      splitValue <- goSplitFunction False value
      modify {variables $= (var::)}
      pure $ NmLet fc var splitValue !(goSplitFunction True sc)
    goSplitFunction False (NmConCase fc sc alts def) = do
        modify { caseCount $= succ }
        let var = extractedMethodArgumentName
        liftedSc <- goSplitFunction False sc
        liftedAlts <- traverse goSplitFunctionCon alts
        liftedDef <- traverse goSplitFunctionDefault def
        pure $ NmApp appliedLambdaSwitchIndicator
            (NmLam fc var (NmConCase fc (NmLocal fc var) liftedAlts liftedDef)) [liftedSc]
    goSplitFunction True expr@(NmConCase fc sc alts def) = do
        let cases = caseCount !get
        modify { caseCount $= succ }
        if cases > maxCasesInMethod
            then extract fc expr
            else do
                liftedSc <- goSplitFunction False sc
                liftedAlts <- traverse goSplitFunctionCon alts
                liftedDef <- traverse goSplitFunctionDefault def
                pure $ NmConCase fc liftedSc liftedAlts liftedDef
    goSplitFunction False (NmConstCase fc sc alts def) = do
        modify { caseCount $= succ }
        let var = extractedMethodArgumentName
        liftedAlts <- traverse goSplitFunctionConst alts
        liftedDef <- traverse goSplitFunctionDefault def
        liftedSc <- goSplitFunction False sc
        pure $ NmApp appliedLambdaSwitchIndicator
            (NmLam fc var $ NmConstCase fc (NmLocal fc var) liftedAlts liftedDef) [liftedSc]
    goSplitFunction True expr@(NmConstCase fc sc alts def) = do
        let cases = caseCount !get
        modify { caseCount $= succ }
        if cases > maxCasesInMethod
            then extract fc expr
            else do
                liftedSc <- goSplitFunction False sc
                liftedAlts <- traverse goSplitFunctionConst alts
                liftedDef <- traverse goSplitFunctionDefault def
                pure $ NmConstCase fc liftedSc liftedAlts liftedDef
    goSplitFunction _ (NmLam fc param sc) = do
      let vars = variables !get
      let oldCaseCount = caseCount !get
      modify {variables $= (param::), caseCount := 0}
      let splitExpr = NmLam fc param !(goSplitFunction True sc)
      modify {variables := vars, caseCount := oldCaseCount}
      pure splitExpr
    goSplitFunction _ (NmApp fc f args) =
        pure $ NmApp fc !(goSplitFunction False f) !(traverse (goSplitFunction False) args)
    goSplitFunction _ expr@(NmCon fc name conInfo tag args) =
        pure $ NmCon fc name conInfo tag !(traverse (goSplitFunction False) args)
    goSplitFunction _ (NmOp fc f args) = pure $ NmOp fc f !(traverse (goSplitFunction False) args)
    goSplitFunction _ (NmExtPrim fc f args) = pure $ NmExtPrim fc f !(traverse (goSplitFunction False) args)
    goSplitFunction _ (NmForce fc reason t) = pure $ NmForce fc reason !(goSplitFunction False t)
    goSplitFunction _ (NmDelay fc reason t) = pure $ NmDelay fc reason !(goSplitFunction True t)
    goSplitFunction _ expr = pure expr

    goSplitFunctionDefault : NamedCExp -> State SplitFunctionState NamedCExp
    goSplitFunctionDefault body = goSplitFunction True body

    goSplitFunctionCon : NamedConAlt -> State SplitFunctionState NamedConAlt
    goSplitFunctionCon (MkNConAlt n conInfo tag args body) = do
      let usedVars = filter (flip used body . jvmSimpleName) args
      let vars = variables !get
      modify {variables $= (usedVars ++)}
      let splitExpr = MkNConAlt n conInfo tag args !(goSplitFunction True body)
      modify {variables := vars} -- Reset variables as we exit scope
      pure splitExpr

    goSplitFunctionConst : NamedConstAlt -> State SplitFunctionState NamedConstAlt
    goSplitFunctionConst (MkNConstAlt constant body) = do
      let vars = variables !get
      let splitExpr = MkNConstAlt constant !(goSplitFunction True body)
      modify {variables := vars} -- Reset variables as we exit scope
      pure splitExpr

    extract : FC -> NamedCExp -> State SplitFunctionState NamedCExp
    extract fc expr = do
      let extractedFunctionIndex = functionIndex !get
      let oldCaseCount = caseCount !get
      modify { functionIndex $= succ, caseCount := 0 }
      let vars = variables !get
      let functionName = functionName !get
      let extractedFunctionName = appendToJvmName (extractedFunctionLabel ++ show extractedFunctionIndex) functionName
      body <- goSplitFunction True expr
      modify { caseCount := oldCaseCount }
      let usedVars = filter (flip used body . jvmSimpleName) vars
      let newFunction = MkFunction extractedFunctionName fc usedVars body
      modify {functions $= (newFunction ::)}
      pure $ NmApp fc (NmRef fc extractedFunctionName) (NmLocal fc <$> usedVars)

splitFunction : Jname -> List Name -> NamedCExp -> (NamedCExp, List TailRec.Function)
splitFunction functionName args expr =
  let initialState = MkSplitFunctionState 0 functionName 0 args []
      (state, expr) = runState initialState (goSplitFunction True expr)
  in (expr, state.functions)

mutual
    doGetFreeVariables : SortedSet String -> SortedSet String -> NamedCExp -> SortedSet String
    doGetFreeVariables freeVariables boundVariables (NmLocal fc var) =
        let varName = jvmSimpleName var
        in
            if SortedSet.contains varName boundVariables
                then freeVariables
                else SortedSet.insert varName freeVariables
    doGetFreeVariables freeVariables boundVariables (NmLam _ parameterName body) =
        doGetFreeVariables freeVariables (SortedSet.insert (jvmSimpleName parameterName) boundVariables) body
    doGetFreeVariables freeVariables boundVariables (NmLet _ var value body) =
        let newFreeVariables = doGetFreeVariables freeVariables boundVariables value
            newBoundVariables = SortedSet.insert (jvmSimpleName var) boundVariables
        in doGetFreeVariables newFreeVariables newBoundVariables body
    doGetFreeVariables freeVariables boundVariables (NmApp _ (NmRef _ _) args) =
        getExpressionsFreeVariables freeVariables boundVariables args
    doGetFreeVariables freeVariables boundVariables (NmApp _ f args) =
        getExpressionsFreeVariables freeVariables boundVariables (f :: args)
    doGetFreeVariables freeVariables boundVariables (NmCon _ _ _ _ args) =
        getExpressionsFreeVariables freeVariables boundVariables args
    doGetFreeVariables freeVariables boundVariables (NmOp _ _ args) =
        getExpressionsFreeVariables freeVariables boundVariables $ toList args
    doGetFreeVariables freeVariables boundVariables (NmExtPrim _ _ args) =
        getExpressionsFreeVariables freeVariables boundVariables args
    doGetFreeVariables freeVariables boundVariables (NmForce _ _ t) =
        doGetFreeVariables freeVariables boundVariables t
    doGetFreeVariables freeVariables boundVariables (NmDelay _ _ t) =
        doGetFreeVariables freeVariables boundVariables t
    doGetFreeVariables freeVariables boundVariables (NmConCase _ sc alts def) =
        let switchExprFreeVariables = doGetFreeVariables freeVariables boundVariables sc
            altsFreeVariables = doGetFreeVariablesCon switchExprFreeVariables boundVariables alts
        in maybe altsFreeVariables (doGetFreeVariables altsFreeVariables boundVariables) def
    doGetFreeVariables freeVariables boundVariables (NmConstCase _ sc alts def) =
        let switchExprFreeVariables = doGetFreeVariables freeVariables boundVariables sc
            altsFreeVariables = doGetFreeVariablesConst switchExprFreeVariables boundVariables alts
        in maybe altsFreeVariables (doGetFreeVariables altsFreeVariables boundVariables) def
    doGetFreeVariables freeVariables _ _ = freeVariables

    getExpressionsFreeVariables : SortedSet String -> SortedSet String -> List NamedCExp -> SortedSet String
    getExpressionsFreeVariables freeVariables boundVariables expressions = go freeVariables expressions where
        go : SortedSet String -> List NamedCExp -> SortedSet String
        go freeVariables [] = freeVariables
        go freeVariables (arg :: args) = go (doGetFreeVariables freeVariables boundVariables arg) args

    doGetFreeVariablesCon : SortedSet String -> SortedSet String -> List NamedConAlt -> SortedSet String
    doGetFreeVariablesCon freeVariables _ [] = freeVariables
    doGetFreeVariablesCon freeVariables boundVariables ((MkNConAlt _ _ _ properties sc) :: rest) =
        let newBoundVariables = SortedSet.union boundVariables (SortedSet.fromList (jvmSimpleName <$> properties))
        in doGetFreeVariablesCon (doGetFreeVariables freeVariables newBoundVariables sc) boundVariables rest

    doGetFreeVariablesConst : SortedSet String -> SortedSet String -> List NamedConstAlt -> SortedSet String
    doGetFreeVariablesConst freeVariables _ [] = freeVariables
    doGetFreeVariablesConst freeVariables boundVariables ((MkNConstAlt _ sc) :: rest) =
        doGetFreeVariablesConst (doGetFreeVariables freeVariables boundVariables sc) boundVariables rest

getFreeVariables : SortedSet String -> NamedCExp -> SortedSet String
getFreeVariables boundVariables expr = doGetFreeVariables SortedSet.empty boundVariables expr

mutual
    markTailRecursion : NamedCExp -> Reader (Jname, String) NamedCExp
    markTailRecursion expr@(NmApp fc (NmRef nameFc idrisName) args) =
        let functionName = jvmName (snd !ask) idrisName
        in if functionName == fst !ask
               then pure $ NmApp fc (NmRef nameFc idrisTailRecName) args
               else pure expr
    markTailRecursion expr@(NmLet fc var value body) =
        NmLet fc var value <$> markTailRecursion body
    markTailRecursion expr@(NmConCase fc sc alts def) = do
        tailRecursionMarkedAlts <- traverse markTailRecursionConAlt alts
        tailRecursionMarkedDefault <- traverse markTailRecursion def
        pure (NmConCase fc sc tailRecursionMarkedAlts tailRecursionMarkedDefault)
    markTailRecursion (NmConstCase fc sc alts def) = do
        tailRecursionMarkedAlts <- traverse markTailRecursionConstAlt alts
        tailRecursionMarkedDefault <- traverse markTailRecursion def
        pure (NmConstCase fc sc tailRecursionMarkedAlts tailRecursionMarkedDefault)
    markTailRecursion expr = pure expr

    markTailRecursionConAlt : NamedConAlt -> Reader (Jname, String) NamedConAlt
    markTailRecursionConAlt (MkNConAlt name conInfo tag args caseBody) =
        MkNConAlt name conInfo tag args <$> markTailRecursion caseBody

    markTailRecursionConstAlt : NamedConstAlt -> Reader (Jname, String) NamedConstAlt
    markTailRecursionConstAlt (MkNConstAlt constant caseBody) = MkNConstAlt constant <$> markTailRecursion caseBody

exitInferenceScope : {auto stateRef: Ref AsmState AsmState} -> Int -> Core ()
exitInferenceScope scopeIndex = updateCurrentScopeIndex scopeIndex

enterInferenceScope : {auto stateRef: Ref AsmState AsmState} -> Int -> Int -> Core ()
enterInferenceScope lineNumberStart lineNumberEnd = do
    parentScopeIndex <- getCurrentScopeIndex
    scopeIndex <- newScopeIndex
    parentScope <- getScope parentScopeIndex
    variableTypes <- coreLift $ Map.newTreeMap {key=String} {value=InferredType}
    allVariableTypes <- coreLift $ Map.newTreeMap {key=Int} {value=InferredType}
    variableIndices <- coreLift $ Map.newTreeMap {key=String} {value=Int}
    allVariableIndices <- coreLift $ Map.newTreeMap {key=String} {value=Int}
    let newScope =
        MkScope scopeIndex (Just parentScopeIndex) variableTypes allVariableTypes variableIndices
            allVariableIndices IUnknown (nextVariableIndex parentScope) (lineNumberStart, lineNumberEnd) ("", "") []
    addScopeChild parentScopeIndex scopeIndex
    saveScope newScope
    updateCurrentScopeIndex scopeIndex

createLambdaClosureScope : {auto stateRef: Ref AsmState AsmState} -> Int -> Int -> List String -> Scope -> Core Scope
createLambdaClosureScope scopeIndex childScopeIndex closureVariables parentScope = do
    lambdaClosureVariableIndices <- coreLift $ Map.fromList $ getLambdaClosureVariableIndices [] 0 closureVariables
    variableTypes <- coreLift $ Map.newTreeMap {key=String} {value=InferredType}
    allVariableTypes <- coreLift $ Map.newTreeMap {key=Int} {value=InferredType}
    allVariableIndices <- coreLift $ Map.newTreeMap {key=String} {value=Int}
    pure $ MkScope scopeIndex (Just $ index parentScope) variableTypes allVariableTypes
        lambdaClosureVariableIndices allVariableIndices IUnknown (cast $ length closureVariables)
        (lineNumbers parentScope) ("", "") [childScopeIndex]
  where
    getLambdaClosureVariableIndices : List (String, Int) -> Int -> List String -> List (String, Int)
    getLambdaClosureVariableIndices acc _ [] = acc
    getLambdaClosureVariableIndices acc index (var :: vars) =
        getLambdaClosureVariableIndices ((var, index) :: acc) (index + 1) vars

enterInferenceLambdaScope : {auto stateRef: Ref AsmState AsmState} -> Int -> Int -> Maybe Name -> NamedCExp -> Core ()
enterInferenceLambdaScope lineNumberStart lineNumberEnd parameterName expr = do
        parentScopeIndex <- getCurrentScopeIndex
        scopeIndex <- newScopeIndex
        let boundVariables = maybe SortedSet.empty (flip SortedSet.insert SortedSet.empty . jvmSimpleName) parameterName
        let freeVariables = getFreeVariables boundVariables expr
        let usedVariables = filter (flip SortedSet.contains freeVariables) !(retrieveVariables parentScopeIndex)
        variableTypes <- coreLift $ Map.newTreeMap {key=String} {value=InferredType}
        allVariableTypes <- coreLift $ Map.newTreeMap {key=Int} {value=InferredType}
        variableIndices <- coreLift $ Map.newTreeMap {key=String} {value=Int}
        allVariableIndices <- coreLift $ Map.newTreeMap {key=String} {value=Int}
        newScope <- case usedVariables  of
            nonEmptyUsedVariables@(_ :: _) => do
                parentScope <- getScope parentScopeIndex
                lambdaParentScopeIndex <- newScopeIndex
                closureScope <- createLambdaClosureScope lambdaParentScopeIndex scopeIndex nonEmptyUsedVariables
                    parentScope
                saveScope closureScope
                let closureVariableCount = nextVariableIndex closureScope
                pure $ MkScope scopeIndex (Just lambdaParentScopeIndex) variableTypes allVariableTypes
                    variableIndices allVariableIndices IUnknown closureVariableCount (lineNumberStart, lineNumberEnd)
                    ("", "") []
            [] => pure $ MkScope scopeIndex Nothing variableTypes allVariableTypes variableIndices allVariableIndices
                IUnknown 0 (lineNumberStart, lineNumberEnd) ("", "") []
        saveScope newScope
        updateCurrentScopeIndex scopeIndex

withInferenceScope : {auto stateRef: Ref AsmState AsmState} -> Int -> Int -> Core result -> Core result
withInferenceScope lineNumberStart lineNumberEnd op = do
    scopeIndex <- getCurrentScopeIndex
    enterInferenceScope lineNumberStart lineNumberEnd
    result <- op
    exitInferenceScope scopeIndex
    pure result

withInferenceLambdaScope : {auto stateRef: Ref AsmState AsmState} -> Int -> Int -> Maybe Name -> NamedCExp
                         -> Core result -> Core result
withInferenceLambdaScope lineNumberStart lineNumberEnd parameterName expr op = do
    scopeIndex <- getCurrentScopeIndex
    enterInferenceLambdaScope lineNumberStart lineNumberEnd parameterName expr
    result <- op
    exitInferenceScope scopeIndex
    pure result

public export
data LambdaType = DelayedLambda | FunctionLambda | Function2Lambda | Function3Lambda | Function4Lambda |
                    Function5Lambda

export
Eq LambdaType where
    DelayedLambda == DelayedLambda = True
    FunctionLambda == FunctionLambda = True
    Function2Lambda == Function2Lambda = True
    Function3Lambda == Function3Lambda = True
    Function4Lambda == Function4Lambda = True
    Function5Lambda == Function5Lambda = True
    _ == _ = False

export
Show LambdaType where
  show DelayedLambda = "DelayedLambda"
  show FunctionLambda = "FunctionLambda"
  show Function2Lambda = "Function2Lambda"
  show Function3Lambda = "Function3Lambda"
  show Function4Lambda = "Function4Lambda"
  show Function5Lambda = "Function5Lambda"

export
getLambdaTypeByParameter : (parameterName: Maybe Name) -> LambdaType
getLambdaTypeByParameter Nothing = DelayedLambda
getLambdaTypeByParameter _ = FunctionLambda

export
getLambdaInterfaceMethodName : LambdaType -> String
getLambdaInterfaceMethodName DelayedLambda = "evaluate"
getLambdaInterfaceMethodName _ = "apply"

export
getSamDesc : LambdaType -> String
getSamDesc DelayedLambda = "()Ljava/lang/Object;"
getSamDesc FunctionLambda = getMethodDescriptor $ MkInferredFunctionType inferredObjectType [inferredObjectType]
getSamDesc Function2Lambda =
  getMethodDescriptor $ MkInferredFunctionType inferredObjectType $ replicate 2 inferredObjectType
getSamDesc Function3Lambda =
  getMethodDescriptor $ MkInferredFunctionType inferredObjectType $ replicate 3 inferredObjectType
getSamDesc Function4Lambda =
  getMethodDescriptor $ MkInferredFunctionType inferredObjectType $ replicate 4 inferredObjectType
getSamDesc Function5Lambda =
  getMethodDescriptor $ MkInferredFunctionType inferredObjectType $ replicate 5 inferredObjectType

export
getLambdaInterfaceType : LambdaType -> InferredType
getLambdaInterfaceType DelayedLambda = delayedType
getLambdaInterfaceType _ = inferredLambdaType

export
getLambdaImplementationMethodReturnType : LambdaType -> InferredType
getLambdaImplementationMethodReturnType _ = inferredObjectType

export
getConstantType : {auto stateRef: Ref AsmState AsmState} -> List NamedConstAlt -> Core InferredType
getConstantType [] = throw $ GenericMsg emptyFC "Unknown constant switch type"
getConstantType ((MkNConstAlt constant _) :: _) = case constant of
    I _ => pure IInt
    I8 _ => pure IInt
    I16 _ => pure IInt
    I32 _ => pure IInt
    I64 _ => pure ILong
    B8 _ => pure IInt
    B16 _ => pure IInt
    B32 _ => pure IInt
    B64 _ => pure ILong
    Ch _ => pure IInt
    Str _ => pure inferredStringType
    BI _ => pure inferredBigIntegerType
    unsupportedConstant => throw $ GenericMsg emptyFC ("Unsupported constant switch " ++ show unsupportedConstant)

export
getIntConstantValue : {auto stateRef: Ref AsmState AsmState} -> FC -> Primitive.Constant -> Core Int
getIntConstantValue _ (I i) = pure i
getIntConstantValue _ (I8 i) = pure (cast i)
getIntConstantValue _ (I16 i) = pure (cast i)
getIntConstantValue _ (I32 i) = pure (cast i)
getIntConstantValue _ (B8 i) = pure (cast i)
getIntConstantValue _ (B16 i) = pure (cast i)
getIntConstantValue _ (B32 i) = pure (cast i)
getIntConstantValue _ (Ch c) = pure $ ord c
getIntConstantValue _ WorldVal = pure 0
getIntConstantValue _ (PrT _) = pure 0
getIntConstantValue fc x = throw $ GenericMsg fc ("Constant " ++ show x ++ " cannot be converted to integer.")

getConstructorTag : ConInfo -> Maybe Int -> Int
getConstructorTag conInfo tag = case conInfo of
  NOTHING => 0
  NIL => 0
  JUST => 1
  CONS => 1
  _ => fromMaybe 0 tag

export
getConstructorType : String -> Name -> ConInfo -> InferredType
getConstructorType programName name _ =
  let constructorClassName = getIdrisConstructorClassName programName (jvmSimpleName name)
  in IRef constructorClassName Class []

sortConCases : List NamedConAlt -> List NamedConAlt
sortConCases alts = sortBy (comparing getTag) alts where
    getTag : NamedConAlt -> Int
    getTag (MkNConAlt _ conInfo tag _ _) = getConstructorTag conInfo tag

export
isTypeCase : NamedConAlt -> Bool
isTypeCase (MkNConAlt _ _ Nothing _ _) = True
isTypeCase _ = False

-- Whether a body dispatches on type constructors anywhere (a con case with
-- a tagless alternative — the same predicate emission uses to pick the
-- string-based constructor switch).  Such functions must not be
-- specialised: their branches are Type-discriminated and a primitive-typed
-- parameter slot does not match the natural Type-valued dispatch.
export
containsTypeCase : NamedCExp -> Bool
containsTypeCase (NmLam _ _ body) = containsTypeCase body
containsTypeCase (NmLet _ _ value body) = containsTypeCase value || containsTypeCase body
containsTypeCase (NmApp _ f args) = containsTypeCase f || any containsTypeCase args
containsTypeCase (NmCon _ _ _ _ args) = any containsTypeCase args
containsTypeCase (NmOp _ _ args) = any containsTypeCase (toList args)
containsTypeCase (NmExtPrim _ _ args) = any containsTypeCase args
containsTypeCase (NmForce _ _ t) = containsTypeCase t
containsTypeCase (NmDelay _ _ t) = containsTypeCase t
containsTypeCase (NmConCase _ sc alts def) =
  any isTypeCase alts
  || containsTypeCase sc
  || any (\(MkNConAlt _ _ _ _ e) => containsTypeCase e) alts
  || maybe False containsTypeCase def
containsTypeCase (NmConstCase _ sc alts def) =
  containsTypeCase sc
  || any (\(MkNConstAlt _ e) => containsTypeCase e) alts
  || maybe False containsTypeCase def
containsTypeCase _ = False

export
substituteVariableSubMethodBody : NamedCExp -> NamedCExp -> NamedCExp
substituteVariableSubMethodBody variable (NmConCase fc _ alts def) = NmConCase fc variable alts def
substituteVariableSubMethodBody variable (NmConstCase fc _ alts def) = NmConstCase fc variable alts def
substituteVariableSubMethodBody value (NmLet fc var _ sc) = NmLet fc var value sc
substituteVariableSubMethodBody _ expr = expr

combineSwitchTypes : Maybe InferredType -> List InferredType -> InferredType
combineSwitchTypes defaultTy [] = fromMaybe IUnknown defaultTy
combineSwitchTypes defaultTy altTypes@(altTy :: rest) = maybe (go altTy rest) (flip go altTypes) defaultTy where
  go : InferredType -> List InferredType -> InferredType
  go prevTy [] = prevTy
  go prevTy (currTy :: rest) = if prevTy == currTy then go currTy rest else inferredObjectType

createNewVariable : {auto stateRef: Ref AsmState AsmState} -> (variablePrefix: String) -> InferredType -> Core ()
createNewVariable variablePrefix ty = do
    variable <- generateVariable variablePrefix
    addVariableType variable ty

export
canUseMethodReference : {auto stateRef: Ref AsmState AsmState} -> Name -> List Name -> Maybe Name -> List Name -> Core Bool
canUseMethodReference _ _ Nothing _ = pure False
canUseMethodReference functionName args (Just p0) params = do
  Just (MkInferredFunctionType returnType parameterTypes) <- findFunctionType (jvmName !getProgramName functionName)
    | Nothing => throw (GenericMsg emptyFC ("Unable to find function \{show functionName}"))
  pure $ not (any isPrimitive (returnType :: parameterTypes)) && all (uncurry (==)) (zip args (p0 :: params))

export
isIoAction : NamedCExp -> Bool
isIoAction (NmCon _ (UN (Basic "->")) _ _ [argumentType, returnType]) = isIoAction returnType
isIoAction (NmApp _ (NmRef _ name) _) = name == primio "PrimIO"
isIoAction (NmCon _ name _ _ _) = name == primio "IORes"
isIoAction (NmLam fc arg expr) = isIoAction expr
isIoAction expr = False

voidTypeExpr : NamedCExp
voidTypeExpr = NmCon emptyFC (UN (Basic "void")) TYCON Nothing []

runtimeClassNamespace : Namespace
runtimeClassNamespace = mkNamespace "io.github.mmhelloworld.idrisjvm.runtime.Runtime"

tailRecLoopFunctionName : Name
tailRecLoopFunctionName = NS runtimeClassNamespace (UN $ Basic "tailRecFrame")

-- Static helpers on the runtime class (the trampoline frame operations from
-- `Compiler.TailRec` and the loop itself) resolve by name to invokestatic;
-- they have no inferred function type.
isRuntimeClassFunction : Name -> Bool
isRuntimeClassFunction (NS ns _) = ns == runtimeClassNamespace
isRuntimeClassFunction _ = False

-- Fixed signatures for the trampoline frame helpers, matching the primitive
-- overloads in the runtime class: int-typed slot indexes and function
-- indexes keep the hot loop free of Integer boxing, and `tcGetFn`'s int
-- return feeds the `$tcOpt` integer switch without an unbox.
export
runtimeClassFunctionType : Name -> Maybe InferredFunctionType
runtimeClassFunctionType (NS ns (UN (Basic function))) =
  if ns /= runtimeClassNamespace then Nothing else case function of
    "tcNewFrame" => Just $ MkInferredFunctionType inferredObjectType [IInt]
    "tcSet" => Just $ MkInferredFunctionType inferredObjectType [inferredObjectType, IInt, inferredObjectType]
    "tcSetFn" => Just $ MkInferredFunctionType inferredObjectType [inferredObjectType, IInt]
    "tcGet" => Just $ MkInferredFunctionType inferredObjectType [inferredObjectType, IInt]
    "tcGetFn" => Just $ MkInferredFunctionType IInt [inferredObjectType]
    "tcDone" => Just $ MkInferredFunctionType inferredObjectType [inferredObjectType, inferredObjectType]
    "tcResult" => Just $ MkInferredFunctionType inferredObjectType [inferredObjectType]
    "tcIsFrame" => Just $ MkInferredFunctionType IInt [inferredObjectType]
    "tcRelease" => Just $ MkInferredFunctionType IInt [inferredObjectType]
    _ => Nothing
runtimeClassFunctionType _ = Nothing

-- Derive a typed callback signature from a literal lambda's own body for
-- POLYMORPHIC callback slots (type arguments are erased in NamedCExp, so
-- the declaration cannot pin them — e.g. the `a -> b` slot of `map` or
-- the `a -> b -> c` slot of `zipWith`).
-- Each parameter is pinned to a primitive only when every primitive-typed
-- observation of it (as an argument of a primitive operation) agrees; the
-- return type is read off the body's root expression shape.  Purely
-- syntactic — shared verbatim by inference and emission, and stable under
-- rewriteSpecCalls (which only renames NmRef heads).  Anything unclear
-- (conflicting observations, shadowed binders, or no primitive anywhere
-- in the whole signature) yields Nothing and the lambda stays on the
-- natural path.
export
findLambdaCallbackSigN : List Name -> NamedCExp -> Maybe InferredFunctionType
findLambdaCallbackSigN paramNames body = do
    paramTypes <- traverse pin paramNames
    mkCallbackSig (MkInferredFunctionType (rootReturnType body) paramTypes)
  where
    isParam : Name -> NamedCExp -> Bool
    isParam paramName (NmLocal _ n) = n == paramName
    isParam _ _ = False

    -- Expected argument types of the primitive operations that can pin
    -- the parameter.  Mirrors inferExprOp's typing of the same ops.
    opArgTypes : {arity : _} -> PrimFn arity -> List InferredType
    opArgTypes (Add ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (Sub ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (Mul ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (Div ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (Mod ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (Neg ty) = [getInferredType ty]
    opArgTypes (ShiftL ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (ShiftR ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (BAnd ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (BOr ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (BXOr ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (LT ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (LTE ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (EQ ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (GT ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (GTE ty) = [getInferredType ty, getInferredType ty]
    opArgTypes (Cast ty1 _) = [getInferredType ty1]
    opArgTypes DoubleExp = [IDouble]
    opArgTypes DoubleLog = [IDouble]
    opArgTypes DoublePow = [IDouble, IDouble]
    opArgTypes DoubleSin = [IDouble]
    opArgTypes DoubleCos = [IDouble]
    opArgTypes DoubleTan = [IDouble]
    opArgTypes DoubleASin = [IDouble]
    opArgTypes DoubleACos = [IDouble]
    opArgTypes DoubleATan = [IDouble]
    opArgTypes DoubleSqrt = [IDouble]
    opArgTypes DoubleFloor = [IDouble]
    opArgTypes DoubleCeiling = [IDouble]
    opArgTypes _ = []

    opReturnType : {arity : _} -> PrimFn arity -> InferredType
    opReturnType (Add ty) = getInferredType ty
    opReturnType (Sub ty) = getInferredType ty
    opReturnType (Mul ty) = getInferredType ty
    opReturnType (Div ty) = getInferredType ty
    opReturnType (Mod ty) = getInferredType ty
    opReturnType (Neg ty) = getInferredType ty
    opReturnType (ShiftL ty) = getInferredType ty
    opReturnType (ShiftR ty) = getInferredType ty
    opReturnType (BAnd ty) = getInferredType ty
    opReturnType (BOr ty) = getInferredType ty
    opReturnType (BXOr ty) = getInferredType ty
    opReturnType (LT _) = IBool
    opReturnType (LTE _) = IBool
    opReturnType (EQ _) = IBool
    opReturnType (GT _) = IBool
    opReturnType (GTE _) = IBool
    opReturnType (Cast _ ty2) = getInferredType ty2
    opReturnType DoubleExp = IDouble
    opReturnType DoubleLog = IDouble
    opReturnType DoublePow = IDouble
    opReturnType DoubleSin = IDouble
    opReturnType DoubleCos = IDouble
    opReturnType DoubleTan = IDouble
    opReturnType DoubleASin = IDouble
    opReturnType DoubleACos = IDouble
    opReturnType DoubleATan = IDouble
    opReturnType DoubleSqrt = IDouble
    opReturnType DoubleFloor = IDouble
    opReturnType DoubleCeiling = IDouble
    opReturnType StrLength = IInt
    opReturnType StrHead = IChar
    opReturnType StrIndex = IChar
    opReturnType _ = inferredObjectType

    constReturnType : Primitive.Constant -> InferredType
    constReturnType (I _) = IInt
    constReturnType (I8 _) = IInt
    constReturnType (I16 _) = IInt
    constReturnType (I32 _) = IInt
    constReturnType (I64 _) = ILong
    constReturnType (B8 _) = IInt
    constReturnType (B16 _) = IInt
    constReturnType (B32 _) = IInt
    constReturnType (B64 _) = ILong
    constReturnType (Ch _) = IInt
    constReturnType (Db _) = IDouble
    constReturnType _ = inferredObjectType

    rootReturnType : NamedCExp -> InferredType
    rootReturnType (NmOp _ op _) = opReturnType op
    rootReturnType (NmPrimVal _ c) = constReturnType c
    rootReturnType (NmLet _ _ _ e) = rootReturnType e
    rootReturnType _ = inferredObjectType

    -- A binder that rebinds the parameter name shadows it; stop
    -- descending that branch (conservative).
    mutual
      observeList : Name -> List NamedCExp -> List InferredType
      observeList _ [] = []
      observeList paramName (e :: es) = observe paramName e ++ observeList paramName es

      observeConAlt : Name -> NamedConAlt -> List InferredType
      observeConAlt paramName (MkNConAlt _ _ _ argNames e) =
        if any (== paramName) argNames then [] else observe paramName e

      observeConstAlt : Name -> NamedConstAlt -> List InferredType
      observeConstAlt paramName (MkNConstAlt _ e) = observe paramName e

      observe : Name -> NamedCExp -> List InferredType
      observe paramName (NmLam _ p e) = if p == paramName then [] else observe paramName e
      observe paramName (NmLet _ p value e) =
        observe paramName value ++ (if p == paramName then [] else observe paramName e)
      observe paramName (NmApp _ f args) = observe paramName f ++ observeList paramName args
      observe paramName (NmCon _ _ _ _ args) = observeList paramName args
      observe paramName (NmOp _ op args) =
        let argList = toList args
            here = mapMaybe (\(arg, ty) => if isParam paramName arg then Just ty else Nothing)
                     (zip argList (opArgTypes op))
        in here ++ observeList paramName argList
      observe paramName (NmExtPrim _ _ args) = observeList paramName args
      observe paramName (NmForce _ _ e) = observe paramName e
      observe paramName (NmDelay _ _ e) = observe paramName e
      observe paramName (NmConCase _ sc alts def) =
        observe paramName sc ++ concatMap (observeConAlt paramName) alts ++ maybe [] (observe paramName) def
      observe paramName (NmConstCase _ sc alts def) =
        observe paramName sc ++ concatMap (observeConstAlt paramName) alts ++ maybe [] (observe paramName) def
      observe _ _ = []

    -- A parameter pins to the unique primitive observation; no
    -- observation pins to Object; conflicting observations refuse.
    pin : Name -> Maybe InferredType
    pin paramName =
      case nub (filter isPrimitive (observe paramName body)) of
        []   => Just inferredObjectType
        [ty] => Just ty
        _    => Nothing

export
findLambdaCallbackSig : Name -> NamedCExp -> Maybe InferredFunctionType
findLambdaCallbackSig paramName = findLambdaCallbackSigN [paramName]

-- The positional rule shared by inference (inferAppArgs) and emission
-- (assembleExpr's direct-call case): the typed signature for a literal
-- lambda argument at a callback slot.  Concrete decl slots use the
-- declared signature; polymorphic function slots derive one from the
-- lambda body; everything else (including non-lambda arguments) stays
-- natural.
-- True when a literal lambda's syntactic shape can implement the typed
-- signature: an arity-2 signature needs the nested two-lambda shape (the
-- typed implementation method takes both parameters at once); an arity-1
-- signature is implementable by any literal lambda.
export
sigMatchesLambdaShape : InferredFunctionType -> NamedCExp -> Bool
sigMatchesLambdaShape _ (NmLam _ _ (NmLam _ _ _)) = True
sigMatchesLambdaShape sig (NmLam _ _ _) = length sig.parameterTypes == 1
sigMatchesLambdaShape _ _ = False

export
callbackSigForArg : CallbackSlot -> NamedCExp -> Maybe InferredFunctionType
callbackSigForArg (CallbackConcrete sig) lam@(NmLam _ _ _) =
  -- An arity-2 signature needs the two-lambda shape (the typed
  -- implementation method takes both parameters at once); an arity-1
  -- signature types any literal lambda — a nested lambda there just
  -- returns the inner closure as the (reference-typed) result.
  case sig.parameterTypes of
    [_, _] => case lam of
                NmLam _ _ (NmLam _ _ _) => Just sig
                _ => Nothing
    [_] => Just sig
    _ => Nothing
callbackSigForArg (CallbackPoly 2) (NmLam _ p1 (NmLam _ p2 body)) =
  findLambdaCallbackSigN [p1, p2] body
callbackSigForArg (CallbackPoly 1) (NmLam _ param body) = findLambdaCallbackSig param body
callbackSigForArg _ _ = Nothing

-- Emission counterpart of inferAppArgs: per-argument EXPECTED types for a
-- direct call.  A literal lambda at a typed callback slot is assembled
-- expecting the typed interface — in both the rewritten (spec callee,
-- slot already the interface) and natural cases, which is sound because
-- the interface extends java.util.function.Function.  Only the expected
-- types are adjusted; the call's method descriptor must keep the callee's
-- actual parameter types.
export
adjustCallbackSlotTypes : (programName : String) -> List CallbackSlot
                       -> List NamedCExp -> List InferredType -> List InferredType
adjustCallbackSlotTypes programName declSlots (arg :: args) (slot :: slots) =
  let adjusted =
        if isJust (parseCallbackIfaceType slot)
          then slot
          else case callbackSigForArg (fromMaybe CallbackNone (head' declSlots)) arg of
                 Just sig => callbackIfaceType programName sig
                 Nothing => slot
  in adjusted :: adjustCallbackSlotTypes programName (Data.List.drop 1 declSlots) args slots
adjustCallbackSlotTypes _ _ _ slots = slots

-- Reference-type narrowings a function spec can accept: RECORD/UNIT spec
-- classes and TCon-family interfaces registered in the constructor plan
-- (mirrors PlanState.recordSpecClasses/tconIfaceClasses).  The class set is
-- precomputed by `setConSpecialisationPlan` — scanning the plan per
-- argument was quadratic over the whole program.
conPlanNarrowable : SortedSet String -> InferredType -> Bool
conPlanNarrowable narrowableClasses (IRef cls _ _) = SortedSet.contains cls narrowableClasses
conPlanNarrowable _ _ = False

-- Normalize call-site argument types for the callSiteLog: types the
-- specialisation plan can never accept for a spec slot — natural
-- constructor classes and the bare `IdrisObject` interface — are logged
-- as plain Object.  Without this, ONE such argument blocks the spec for
-- every acceptable one: mapAppend/filterAppend never earned their
-- typed-callback variants because their SnocList accumulator argument is
-- a constructor class the plan cannot narrow to.
--
-- Every other type is logged RAW, exactly as before normalization
-- existed.  In particular the callee's natural parameter types must NOT
-- be consulted here: function types keep evolving during the
-- natural-cons-live fixpoint whose type-ripple gate does not re-dirty
-- callers on pure type changes, so a log that depends on callee types
-- can flip between the liveness pass and final assembly — the natural
-- callee is then eliminated as dead while a caller still emits a natural
-- call (NoSuchMethodError on `mkPrec` during a stage-2 self-build).
export
normalizeSiteArgTypes : (conPlanNarrowableClasses : SortedSet String)
                      -> List InferredType -> List InferredType
normalizeSiteArgTypes narrowableClasses = map normalize
  where
    -- `idrisObjectType` is also scrubbed — the extended acceptance in
    -- buildSpecialisationPlan treats it as a no-op narrowing gated behind
    -- a record/family narrowing elsewhere in the signature, so keeping it
    -- fails the strict path for signatures whose only real narrowing is a
    -- typed callback (an `IdrisObject`-typed Nil accumulator blocked
    -- mapAppend's callback spec exactly this way).
    -- Junk = generated reference types the plan can never accept: natural
    -- constructor classes and other program classes that are neither a
    -- registered narrowable class nor a typed callback interface.  JDK and
    -- runtime classes (String, BigInteger, Function3, ChannelIo, ...) are
    -- kept raw — they can legitimately equal a callee's natural slot type.
    isJunk : InferredType -> Bool
    isJunk ty@(IRef cls _ _) =
      ty == idrisObjectType
      || (not (conPlanNarrowable narrowableClasses ty)
          && isNothing (parseCallbackIfaceType ty)
          && not ("java/" `isPrefixOf` cls)
          && not ("io/github/mmhelloworld/" `isPrefixOf` cls))
    isJunk _ = False

    normalize : InferredType -> InferredType
    normalize IUnknown = inferredObjectType
    normalize ty = if isJunk ty then inferredObjectType else ty

export
getJavaLambdaType : {auto stateRef: Ref AsmState AsmState} -> FC -> List NamedCExp -> Core JavaLambdaType
getJavaLambdaType fc [functionType, javaInterfaceType, _] =
    do
      implementationType <- parseFunctionType functionType
      (interfaceTy, methodName, methodType) <- parseJavaInterfaceType javaInterfaceType
      pure $ MkJavaLambdaType interfaceTy methodName methodType implementationType
  where
    parseFunctionType : NamedCExp -> Core InferredFunctionType
    parseFunctionType functionType = do
        types <- go [] functionType
        case types of
          [] => asmCrash ("Invalid Java lambda at " ++ show fc ++ ": " ++ show functionType)
          (returnType :: argTypes) => pure $ MkInferredFunctionType returnType (reverse argTypes)
      where
        go : List InferredType -> NamedCExp -> Core (List InferredType)
        go acc (NmCon _ (UN (Basic "->")) _ _ [argTy, lambdaTy]) = do
          argInferredTy <- tySpec argTy
          restInferredTypes <- go acc lambdaTy
          pure (restInferredTypes ++ (argInferredTy :: acc))
        go acc (NmLam fc arg expr) = go acc expr
        go acc expr@(NmApp _ (NmRef _ name) []) = do
          -- CSE can lift the function type into a shared nil-arity definition
          -- (it occurs both as the lambda type and inside the interface tuple
          -- of a jlambda call): parse through it to keep the SAM descriptor's
          -- precise types.
          programName <- getProgramName
          Just (_, MkNmFun _ def) <- nullableToMaybe <$> getFcAndDefinition (getSimpleName (jvmName programName name))
            | _ => pure (!(tySpec expr) :: acc)
          go acc def
        go acc expr@(NmApp _ (NmRef _ name) [arg]) = go (IInt :: acc) (if name == primio "PrimIO" then arg else expr)
        go acc expr = pure (!(tySpec expr) :: acc)

    throwExpectedStructAtPos : Core a
    throwExpectedStructAtPos =
      asmCrash ("Expected a struct containing interface name and method separated by space at " ++ show fc)

    throwExpectedStruct : String -> Core a
    throwExpectedStruct name =
      asmCrash ("Expected a struct containing interface name and method separated by space at " ++
         show fc ++ " but found " ++ name)

    parseJavaInterfaceType : NamedCExp -> Core (InferredType, String, InferredFunctionType)
    parseJavaInterfaceType expr@(NmCon _ name _ _ [interfaceType, methodTypeExp]) =
        if name == builtin "Pair" then
          case interfaceType of
            NmCon _ name _ _ (NmPrimVal _ (Str namePartsStr) :: _) =>
              if name == structName
                then case words namePartsStr of
                  (interfaceName :: methodName :: _) => do
                    methodType <- parseFunctionType methodTypeExp
                    pure (IRef interfaceName Interface [], methodName, methodType)
                  _ => asmCrash ("Expected interface name and method separated by space at " ++ show fc ++ ": " ++
                        namePartsStr)
                else throwExpectedStruct namePartsStr
            _ => throwExpectedStructAtPos
        else asmCrash ("Expected a tuple containing interface type and method type but found: " ++ showNamedCExp 0 expr)
    parseJavaInterfaceType (NmApp _ (NmRef _ name) _) = do
        -- Look up with the same program-qualified key the definitions map is
        -- built with (getNameStrFcDef): the unqualified simple name misses for
        -- machine names such as the csegen definitions CSE introduces when it
        -- shares an interface-tuple type across jlambda sites. The lookup
        -- answers null for names with no compiled body: report it instead of
        -- crashing on the null.
        programName <- getProgramName
        let functionKey = getSimpleName (jvmName programName name)
        Just (_, MkNmFun _ def) <- nullableToMaybe <$> getFcAndDefinition functionKey
          | _ => asmCrash ("Expected a function returning a tuple containing interface type and method type at " ++
                   show fc ++ " for " ++ show name)
        parseJavaInterfaceType def
    parseJavaInterfaceType (NmDelay _ _ expr) = parseJavaInterfaceType expr
    parseJavaInterfaceType expr = asmCrash ("Expected a tuple containing interface type and method type but found: " ++ showNamedCExp 0 expr)

getJavaLambdaType fc exprs = asmCrash ("Invalid Java lambda at " ++ show fc ++ ": " ++ show exprs)

mutual
    inferExpr : {auto stateRef: Ref AsmState AsmState} -> NamedCExp -> Core InferredType
    inferExpr (NmDelay _ _ expr) = inferExprLam AppliedLambdaUnknown Nothing Nothing expr
    inferExpr expr@(NmLocal _ var) = retrieveVariableType (jvmSimpleName var)
    inferExpr (NmRef _ name) = pure IUnknown
    inferExpr app@(NmApp _ (NmRef _ name) args) = inferExprApp app
    inferExpr (NmApp fc (NmLam _ var body) [expr]) =
        inferExprLam (getAppliedLambdaType fc) (Just expr) (Just var) body
    inferExpr (NmLam _ var body) = inferExprLam AppliedLambdaUnknown Nothing (Just var) body
    inferExpr (NmLet fc var value expr) = inferExprLet fc var value expr
    inferExpr app@(NmApp _ _ _) = inferExprApp app
    inferExpr expr@(NmCon fc name conInfo tag args) = inferExprCon fc name conInfo tag args
    inferExpr (NmOp _ fn args) = inferExprOp fn args
    inferExpr (NmExtPrim fc fn args) = inferExtPrim fc (toPrim fn) args
    inferExpr (NmForce _ _ expr) = do
        ignore $ inferExpr expr
        pure inferredObjectType

    inferExpr (NmConCase _ sc [] Nothing) = pure IUnknown
    inferExpr (NmConCase _ sc [] (Just def)) = do
        ignore $ inferConstructorSwitchExpr sc
        inferExpr def
    inferExpr (NmConCase _ sc [MkNConAlt name conInfo _ args expr] Nothing) = do
        discriminantVar <- inferConstructorSwitchExpr sc
        inferConCaseExpr discriminantVar name conInfo args expr
    inferExpr (NmConCase _ sc alts def) = do
        discriminantVar <- inferConstructorSwitchExpr sc
        let hasTypeCase = any isTypeCase alts
        when hasTypeCase $ do
            createNewVariable "constructorCaseExpr" inferredStringType
            createNewVariable "hashCodePosition" IInt
        let sortedAlts = if hasTypeCase then alts else sortConCases alts
        altTypes <- traverse (inferExprConAlt discriminantVar) sortedAlts
        defaultTy <- traverseOpt inferExprWithNewScope def
        pure $ combineSwitchTypes defaultTy altTypes

    inferExpr (NmConstCase fc sc [] Nothing) = pure IUnknown
    inferExpr (NmConstCase fc sc [] (Just expr)) = inferExpr expr
    inferExpr (NmConstCase fc sc alts def) = do
        constantType <- getConstantType alts
        ignore $ inferExpr sc
        when (constantType /= IInt) $ do
            constantExprVariable <- generateVariable "constantCaseExpr"
            -- Integer switches: the constant type is a marker (BigInteger);
            -- the runtime scrutinee is the canonical Long-or-BigInteger
            -- representation typed Object (mirrors assembleConstantSwitch)
            let scrutineeType = if constantType == inferredBigIntegerType
                                  then inferredObjectType
                                  else constantType
            addVariableType constantExprVariable scrutineeType
            hashCodePositionVariable <- generateVariable "hashCodePosition"
            addVariableType hashCodePositionVariable IInt
        sortedAlts <- sortConstCases constantType alts
        altTypes <- traverse inferExprConstAlt sortedAlts
        defaultTy <- traverseOpt inferExprWithNewScope def
        pure $ combineSwitchTypes defaultTy altTypes
      where
        getConstant : NamedConstAlt -> Primitive.Constant
        getConstant (MkNConstAlt constant _) = constant

        sortConstCases : InferredType -> List NamedConstAlt -> Core (List NamedConstAlt)
        sortConstCases IInt alts = do
            constValues <- traverse (getIntConstantValue fc . getConstant) alts
            pure $ fst <$> (sortBy (comparing snd) $ zip alts constValues)
        sortConstCases _ alts = pure alts

    inferExpr (NmPrimVal fc (I _)) = pure IInt
    inferExpr (NmPrimVal fc (I8 _)) = pure IInt
    inferExpr (NmPrimVal fc (I16 _)) = pure IInt
    inferExpr (NmPrimVal fc (I32 _)) = pure IInt
    inferExpr (NmPrimVal fc (I64 _)) = pure ILong
    inferExpr (NmPrimVal fc (B8 _)) = pure IInt
    inferExpr (NmPrimVal fc (B16 _)) = pure IInt
    inferExpr (NmPrimVal fc (B32 _)) = pure IInt
    inferExpr (NmPrimVal fc (B64 _)) = pure ILong
    inferExpr (NmPrimVal fc (BI _)) = pure inferredObjectType
    inferExpr (NmPrimVal fc (Str _)) = pure inferredStringType
    inferExpr (NmPrimVal fc (Ch _)) = pure IChar
    inferExpr (NmPrimVal fc (Db _)) = pure IDouble
    inferExpr (NmPrimVal fc _) = pure IInt
    inferExpr (NmErased fc) = pure IInt
    inferExpr (NmCrash fc msg) = pure IUnknown

    -- Process the discriminant of an `NmConCase` and return its variable
    -- name.  When the discriminant is a local (typically a function
    -- parameter), the existing variable type is preserved — `addVariableType`
    -- is a no-op for parameter-bound names, so a spec'd function's
    -- `IRef SpecClass` parameter type survives this step and can be observed
    -- by `inferConCaseExpr` (which uses it to seed bound-variable types
    -- from the spec's slot types).
    inferConstructorSwitchExpr : {auto stateRef: Ref AsmState AsmState} -> NamedCExp -> Core String
    inferConstructorSwitchExpr (NmLocal _ var) = do
        let idrisObjectVariable = jvmSimpleName var
        addVariableType idrisObjectVariable idrisObjectType
        pure idrisObjectVariable
    inferConstructorSwitchExpr sc = do
        idrisObjectVariable <- generateVariable "constructorSwitchValue"
        ignore $ inferExpr sc
        addVariableType idrisObjectVariable idrisObjectType
        pure idrisObjectVariable

    inferExprConstAlt : {auto stateRef: Ref AsmState AsmState} -> NamedConstAlt -> Core InferredType
    inferExprConstAlt (MkNConstAlt _ expr) = inferExprWithNewScope expr

    inferExprWithNewScope : {auto stateRef: Ref AsmState AsmState} -> NamedCExp -> Core InferredType
    inferExprWithNewScope expr = do
         (lineStart, lineEnd) <- getScopeLines expr
         withInferenceScope lineStart lineEnd $ inferExpr expr

    inferConCaseExpr : {auto stateRef: Ref AsmState AsmState} -> String -> Name -> ConInfo -> List Name -> NamedCExp -> Core InferredType
    inferConCaseExpr discriminantVar name conInfo args expr = do
            -- Two paths seed the bound variable types from a spec's slot
            -- types here during inference (`updateScopeVariableTypes` then
            -- propagates them into every scope's `allVariableTypes` so the
            -- body's `NmLocal` loads use the right instruction):
            --
            -- (a) `findByClass`: the discriminant variable is already typed
            --     as an `IRef SpecClass` for the constructor — typical of a
            --     spec'd function whose param type was narrowed.  No
            --     soundness check needed: the JVM already verified the
            --     discriminant is that class at function entry.
            --
            -- (b) `uniqueSafe`: the discriminant has a general type, but
            --     the constructor belongs to a single-constructor data type
            --     (`RECORD`/`UNIT`), has exactly one spec entry, and the
            --     natural class is dead.  The single-constructor guard
            --     matters for soundness in this path: extracting a
            --     primitive-typed field from one variant of a sum type
            --     would otherwise let that variable flow into a slot
            --     another caller fills with a sibling variant's field.
            conPlan <- getConSpecialisationPlan
            natLive <- getNaturalConsLive
            discriminantTy <- retrieveVariableType discriminantVar
            let entries = fromMaybe [] (SortedMap.lookup name conPlan)
            let mByClass : Maybe (List InferredType)
                mByClass = case discriminantTy of
                  IRef varClass _ _ =>
                    (\sc => sc.fieldTypes) <$> find (\sc => sc.specClassName == varClass) entries
                  _ => Nothing
            -- (c) `mByFamily`: the discriminant is typed as a TCon
            --     family-instantiation interface (e.g. `Maybe$I`, `Run$F`).
            --     Mirrors Codegen's `assembleConCaseExpr` family path via
            --     the shared `findUniqueFamilyMember` (uniqueness-checked).
            --     No natural-liveness gate: emission reads through the
            --     interface's typed accessors, which BOTH carriers
            --     implement (spec classes as field reads, natural classes
            --     as unboxing bridges), so a live natural sibling
            --     inhabiting the interface-typed discriminant is safe.
            let mByFamily : Maybe (List InferredType)
                mByFamily = case discriminantTy of
                  IRef varClass Interface _ =>
                    (\sc => sc.fieldTypes) <$> findUniqueFamilyMember conPlan name varClass
                  _ => Nothing
            let mUniqueSafe : Maybe (List InferredType)
                mUniqueSafe = if not (isSingleConstructor conInfo)
                  then Nothing
                  else case entries of
                    [sc] => if SortedSet.contains name natLive
                              then Nothing
                              else Just sc.fieldTypes
                    _ => Nothing
            -- (d) `mGuarded`: nothing above says which class the value has,
            --     but the constructor has one specialised class.  The
            --     fields that are declared as primitives are read through
            --     the class's guarded readers, which return the field of an
            --     instance and convert the boxed property of any other
            --     carrier, so no proof is needed.  The other fields stay
            --     untyped (`guardedConSlots`).
            declaredSlots <- getDeclaredConSlots
            let mGuarded = guardedConSlots declaredSlots name entries
            let mSlotTypes = mByClass <|> mByFamily <|> mUniqueSafe <|> mGuarded
            traverse_ (inferArg mSlotTypes) (zip args [0 .. length args])
            inferExpr expr
        where
            isSingleConstructor : ConInfo -> Bool
            isSingleConstructor RECORD = True
            isSingleConstructor UNIT   = True
            isSingleConstructor _      = False

            -- Seed primitive slot types AND refined reference slot types
            -- (recursive slots typed as the family interface, e.g.
            -- `Node$I$L$L`'s subtrees as `Tree$I$L$L`).  Emission's `bindArg`
            -- stores the typed accessor's result at the slot type, so the
            -- variable type here must match — and a family-typed loop
            -- variable is what lets `$idrisTailRec` reassignment skip the
            -- per-iteration checkcast.  Plain Object slots stay unseeded
            -- (the variable keeps its default Object type).
            shouldSeed : InferredType -> Bool
            shouldSeed slotTy =
              isPrimitive slotTy ||
                (case slotTy of
                   IRef cls _ _ => cls /= "java/lang/Object"
                   _ => False)

            inferArg : Maybe (List InferredType) -> (Name, Nat) -> Core ()
            inferArg mSlotTypes (var, index) =
                let variableName = jvmSimpleName var
                in when (used variableName expr) $ do
                     createVariable variableName
                     case mSlotTypes of
                       Just slots => case drop index slots of
                                       (slotTy :: _) =>
                                         when (shouldSeed slotTy) $
                                           addVariableType variableName slotTy
                                       [] => pure ()
                       Nothing => pure ()

    inferExprConAlt : {auto stateRef: Ref AsmState AsmState} -> String -> NamedConAlt -> Core InferredType
    inferExprConAlt discriminantVar (MkNConAlt name conInfo _ args expr) = do
      (lineStart, lineEnd) <- getScopeLines expr
      withInferenceScope lineStart lineEnd $ inferConCaseExpr discriminantVar name conInfo args expr

    inferBinaryOp : {auto stateRef: Ref AsmState AsmState} -> InferredType -> NamedCExp -> NamedCExp -> Core InferredType
    inferBinaryOp ty x y = do
        ignore $ inferExpr x
        ignore $ inferExpr y
        pure ty

    inferBoolOp : {auto stateRef: Ref AsmState AsmState} -> NamedCExp -> NamedCExp -> Core InferredType
    inferBoolOp x y = do
        ignore $ inferExpr x
        ignore $ inferExpr y
        pure IBool

    inferUnaryOp : {auto stateRef: Ref AsmState AsmState} -> InferredType -> NamedCExp -> Core InferredType
    inferUnaryOp ty x = do
      ignore $ inferExpr x
      pure ty

    inferExtPrim : {auto stateRef: Ref AsmState AsmState} -> FC -> ExtPrim -> List NamedCExp -> Core InferredType
    inferExtPrim fc GetStaticField descriptors = inferExtPrim fc JvmStaticMethodCall descriptors
    inferExtPrim fc SetStaticField descriptors = inferExtPrim fc JvmStaticMethodCall descriptors
    inferExtPrim fc GetInstanceField descriptors = inferExtPrim fc JvmStaticMethodCall descriptors
    inferExtPrim fc SetInstanceField descriptors = inferExtPrim fc JvmStaticMethodCall descriptors
    inferExtPrim fc JvmInstanceMethodCall descriptors =
      inferExtPrim fc JvmStaticMethodCall descriptors
    inferExtPrim fc JvmStaticMethodCall [ret, NmApp _ _ [functionNamePrimVal], fargs, world] =
      inferExtPrim fc JvmStaticMethodCall [ret, functionNamePrimVal, fargs, world]
    inferExtPrim _ JvmStaticMethodCall [ret, _, fargs, _]
      = do args <- getFArgs fargs
           methodReturnType <- tySpec ret
           traverse_ inferExpr $ map snd args
           pure $ if methodReturnType == IVoid then inferredObjectType else methodReturnType
    inferExtPrim fc JvmSuper [clazz, fargs, world] = do
      rootMethodName <- getRootMethodName
      if (endsWith (methodName rootMethodName) "$ltinit$gt")
        then inferExtPrim fc JvmStaticMethodCall [voidTypeExpr, NmErased fc, fargs, world]
        else pure IUnknown
    inferExtPrim _ NewArray [_, size, val, _] = do
        ignore $ inferExpr size
        ignore $ inferExpr val
        pure arrayListType
    inferExtPrim _ ArrayGet [_, arr, pos, _] = do
        ignore $ inferExpr arr
        ignore $ inferExpr pos
        pure IUnknown
    inferExtPrim _ ArraySet [_, arr, pos, val, _] = do
        ignore $ inferExpr arr
        ignore $ inferExpr pos
        ignore $ inferExpr val
        pure inferredObjectType
    inferExtPrim _ JvmNewArray [tyExpr, size, _] = do
        ignore $ inferExpr size
        elemTy <- tySpec tyExpr
        pure $ IArray elemTy
    inferExtPrim _ JvmSetArray [tyExpr, index, val, arr, _] = do
        elemTy <- tySpec tyExpr
        ignore $ inferExpr arr
        ignore $ inferExpr index
        ignore $ inferExpr val
        pure inferredObjectType
    inferExtPrim _ JvmGetArray [tyExpr, index, arr, _] = do
        elemTy <- tySpec tyExpr
        ignore $ inferExpr arr
        ignore $ inferExpr index
        pure elemTy
    inferExtPrim _ JvmArrayLength [tyExpr, arr] = do
        elemTy <- tySpec tyExpr
        ignore $ inferExpr arr
        pure IInt
    inferExtPrim _ NewIORef [_, val, world] = do
        ignore $ inferExpr val
        pure refType
    inferExtPrim _ ReadIORef [_, ref, world] = do
        ignore $ inferExpr ref
        pure IUnknown
    inferExtPrim _ WriteIORef [_, ref, val, world] = do
        ignore $ inferExpr ref
        ignore $ inferExpr val
        pure inferredObjectType
    inferExtPrim _ SysOS [] = pure inferredStringType
    inferExtPrim _ SysCodegen [] = pure inferredStringType
    inferExtPrim _ VoidElim _ = pure inferredObjectType
    inferExtPrim _ JvmClassLiteral [_] = pure $ IRef "java/lang/Class" Class []
    inferExtPrim _ JvmInstanceOf [_, obj, _] = do
      ignore $ inferExpr obj
      pure IBool
    inferExtPrim _ JvmRefEq [_, _, x, y] = inferBoolOp x y
    inferExtPrim fc JavaLambda [functionType, javaInterfaceType, lambda] = do
      ignore $ inferExpr lambda
      IFunction <$> getJavaLambdaType fc [functionType, javaInterfaceType, lambda]
    inferExtPrim _ MakeFuture [_, action] = do
        ignore $ inferExpr action
        pure inferredForkJoinTaskType
    inferExtPrim _ (Unknown name) _ = asmCrash $ "Can't compile unknown external directive " ++ show name
    inferExtPrim fc prim args = throw $ GenericMsg fc $ "Unsupported external function " ++ show prim ++ "(" ++
        (show $ showNamedCExp 0 <$> args) ++ ")"

    inferExprLamWithParameterType : {auto stateRef: Ref AsmState AsmState} -> Maybe Name
                                  -> (parameterValueExpr: Maybe (Core InferredType)) -> NamedCExp -> Core InferredType
    inferExprLamWithParameterType parameterName parameterValueExpr expr = do
        let hasParameterValue = isJust parameterValueExpr
        (lineStart, lineEnd) <- getScopeLines expr
        let jvmParameterName = jvmSimpleName <$> parameterName
        let lambdaType = getLambdaTypeByParameter parameterName
        lambdaBodyReturnType <- withInferenceLambdaScope lineStart lineEnd parameterName expr $ do
            jname <- getRootMethodName
            scopeIndex <- getCurrentScopeIndex
            ignore $ traverseOpt createVariable jvmParameterName
            valueType <- maybe (pure IUnknown) id parameterValueExpr
            ignore $ traverseOpt (flip addVariableType valueType) jvmParameterName
            lambdaBodyReturnType <- inferExpr expr
            currentScope <- getScope !getCurrentScopeIndex
            saveScope $ { returnType := lambdaBodyReturnType } currentScope
            pure lambdaBodyReturnType
        pure $ if hasParameterValue
            then lambdaBodyReturnType
            else getLambdaInterfaceType lambdaType

    inferExprLamWithParameterType1 : {auto stateRef: Ref AsmState AsmState} -> (isMethodReference : Bool) -> Maybe Name
                                   -> NamedCExp -> Core InferredType
    inferExprLamWithParameterType1 True _ _ = pure inferredLambdaType
    inferExprLamWithParameterType1 False parameterName expr = inferExprLamWithParameterType parameterName Nothing expr

    inferExprLam : {auto stateRef: Ref AsmState AsmState} -> AppliedLambdaType -> (parameterValue: Maybe NamedCExp)
                 -> (parameterName : Maybe Name) -> NamedCExp -> Core InferredType
    inferExprLam appliedLambdaType parameterValue@(Just value) (Just parameterName) lambdaBody = do
        let shouldGenerateVariable = parameterName == extractedMethodArgumentName
        generatedJvmVariableName <-
            if shouldGenerateVariable
                then pure $ jvmSimpleName parameterName ++ show !newDynamicVariableIndex
                else pure $ jvmSimpleName parameterName
        let generatedVariableName =
            if shouldGenerateVariable
                then UN $ Basic generatedJvmVariableName
                else parameterName
        let valueExpr = NmLocal (getFC lambdaBody) generatedVariableName
        parentScope <- getScope !getCurrentScopeIndex
        inferExprLamWithParameterType (Just generatedVariableName)
            (Just (inferValue parentScope shouldGenerateVariable generatedJvmVariableName))
            (if appliedLambdaType == AppliedLambdaSwitch || appliedLambdaType == AppliedLambdaLet
                then substituteVariableSubMethodBody valueExpr lambdaBody
                else lambdaBody)
      where
        inferValue : Scope -> Bool -> String -> Core InferredType
        inferValue enclosingScope shouldGenerateVariable variableName = do
            lambdaScopeIndex <- getCurrentScopeIndex
            updateCurrentScopeIndex (index enclosingScope)
            valueType <- inferExpr value
            updateCurrentScopeIndex lambdaScopeIndex
            pure valueType
    inferExprLam _ _ p0 expr@(NmLam _ p1 (NmLam _ p2 (NmLam _ p3 (NmLam _ p4 (NmApp _ (NmRef _ name)
      [NmLocal _ arg0, NmLocal _ arg1, NmLocal _ arg2, NmLocal _ arg3, NmLocal _ arg4]))))) = do
        isMethodReference <- canUseMethodReference name [arg0, arg1, arg2, arg3, arg4] p0 [p1, p2, p3, p4]
        inferExprLamWithParameterType1 isMethodReference p0 expr
    inferExprLam _ _ p0 expr@(NmLam _ p1 (NmLam _ p2 (NmLam _ p3 (NmApp _ (NmRef _ name)
      [NmLocal _ arg0, NmLocal _ arg1, NmLocal _ arg2, NmLocal _ arg3])))) = do
        isMethodReference <- canUseMethodReference name [arg0, arg1, arg2, arg3] p0 [p1, p2, p3]
        inferExprLamWithParameterType1 isMethodReference p0 expr
    inferExprLam _ _ p0 expr@(NmLam _ p1 (NmLam _ p2 (NmApp _ (NmRef _ name)
      [NmLocal _ arg0, NmLocal _ arg1, NmLocal _ arg2]))) = do
        isMethodReference <- canUseMethodReference name [arg0, arg1, arg2] p0 [p1, p2]
        inferExprLamWithParameterType1 isMethodReference p0 expr
    inferExprLam _ _ p0 expr@(NmLam _ p1 (NmApp _ (NmRef _ name) [NmLocal _ arg0, NmLocal _ arg1])) = do
      isMethodReference <- canUseMethodReference name [arg0, arg1] p0 [p1]
      inferExprLamWithParameterType1 isMethodReference p0 expr
    inferExprLam _ _ p0 expr@(NmApp _ (NmRef _ name) [NmLocal _ arg0]) = do
      isMethodReference <- canUseMethodReference name [arg0] p0 []
      inferExprLamWithParameterType1 isMethodReference p0 expr
    inferExprLam _ _ p0 expr = inferExprLamWithParameterType1 False p0 expr

    inferExprLet : {auto stateRef: Ref AsmState AsmState} -> FC -> (x : Name) -> NamedCExp -> NamedCExp -> Core InferredType
    inferExprLet fc var value expr = do
        let varName = jvmSimpleName var
        createVariable varName
        (valueLineStart, valueLineEnd) <- getScopeLines value
        valueTy <- withInferenceScope valueLineStart valueLineEnd $ inferExpr value
        addVariableType varName valueTy
        (exprLineStart, exprLineEnd) <- getScopeLines expr
        withInferenceScope exprLineStart exprLineEnd $ inferExpr expr

    -- Infer a literal lambda argument destined for a typed callback slot
    -- (higher-order specialisation).  Mirrors inferExprLamWithParameterType
    -- but seeds the parameter variable with the callback signature's
    -- parameter type and types the lambda value as the typed interface.
    -- Seeding is only valid when the call site will be emitted against the
    -- typed interface — i.e. when the resolved callee's slot already
    -- carries the interface type.  assembleSubMethod keys typed lambda
    -- creation off the same condition (the expected parameter type parses
    -- as a callback interface), which is what keeps inference and emission
    -- agreeing on the implementation method descriptors.
    inferCallbackLambda : {auto stateRef: Ref AsmState AsmState} -> InferredFunctionType
                        -> (parameterName : Name) -> NamedCExp -> Core InferredType
    inferCallbackLambda sig parameterName expr = do
        (lineStart, lineEnd) <- getScopeLines expr
        let jvmParameterName = jvmSimpleName parameterName
        let paramType = fromMaybe inferredObjectType (head' sig.parameterTypes)
        -- An arity-2 signature comes with the nested two-lambda shape
        -- (enforced by the dispatch in inferAppArg /
        -- inferSelfTailCallParameter): both parameters live in ONE lambda
        -- scope and the typed implementation method takes them together,
        -- so the inner lambda is dissolved rather than inferred as a
        -- nested closure.
        let (moreParams, bodyExpr) = the (List (String, InferredType), NamedCExp) $
              case (sig.parameterTypes, expr) of
                ([_, p2Type], NmLam _ p2 inner) => ([(jvmSimpleName p2, p2Type)], inner)
                _ => ([], expr)
        ignore $ withInferenceLambdaScope lineStart lineEnd (Just parameterName) expr $ do
            createVariable jvmParameterName
            addVariableType jvmParameterName paramType
            traverse_ (\(name, ty) => do createVariable name; addVariableType name ty) moreParams
            lambdaBodyReturnType <- inferExpr bodyExpr
            currentScope <- getScope !getCurrentScopeIndex
            saveScope $ { returnType := sig.returnType } currentScope
            pure lambdaBodyReturnType
        pure $ callbackIfaceType !getProgramName sig

    -- Per-argument inference for a direct call.  A literal lambda whose
    -- slot expects a typed callback — either because the callee slot
    -- already carries the interface type or because the callee's
    -- declaration pins a concrete primitive callback type — is inferred
    -- SEEDED and logged as the typed interface; emission applies the same
    -- positional rule (see adjustCallbackSlotTypes) and always creates
    -- such a lambda against the interface, which is sound even when the
    -- site is not rewritten to a spec: the interface extends Function.
    -- Non-literal function arguments (variables, partial applications)
    -- deliberately log their natural types and stay on the boxed path.
    inferAppArgs : {auto stateRef: Ref AsmState AsmState} -> List InferredType
                 -> List CallbackSlot -> List NamedCExp -> Core (List InferredType)
    inferAppArgs calleeSlots declSlots [] = pure []
    inferAppArgs calleeSlots declSlots (arg :: rest) = do
        argType <- inferAppArg (head' calleeSlots) (fromMaybe CallbackNone (head' declSlots)) arg
        restTypes <- inferAppArgs (Data.List.drop 1 calleeSlots) (Data.List.drop 1 declSlots) rest
        pure (argType :: restTypes)
      where
        inferAppArg : Maybe InferredType -> CallbackSlot -> NamedCExp -> Core InferredType
        inferAppArg mSlotType declSlot lam@(NmLam _ param body) =
          case the (Maybe InferredFunctionType)
                 ((mSlotType >>= parseCallbackIfaceType) <|> callbackSigForArg declSlot lam) of
            Just sig => if sigMatchesLambdaShape sig lam
                          then inferCallbackLambda sig param body
                          else inferExpr lam
            Nothing => inferExpr lam
        inferAppArg _ _ arg = inferExpr arg

    inferSelfTailCallParameter : {auto stateRef: Ref AsmState AsmState} -> Map Int String
                              -> (NamedCExp, Int) -> Core ()
    inferSelfTailCallParameter argumentNameByIndices (arg, index) = do
        -- Higher-order specialisation: a fresh literal lambda passed in a
        -- self tail call must be seeded against the function's own typed
        -- callback slot — an unseeded inference here would both build the
        -- wrong implementation descriptor and merge `Function` into the
        -- parameter variable's interface type, corrupting the typed apply
        -- in the rest of the body.
        fnParamTypes <- (.inferredFunctionType.parameterTypes) . currentIdrisFunction <$> getState
        let mCallbackSig = the (Maybe InferredFunctionType)
                             (getAt (cast index) fnParamTypes >>= parseCallbackIfaceType)
        ty <- case (mCallbackSig, arg) of
                (Just sig, NmLam _ param body) =>
                  if sigMatchesLambdaShape sig arg
                    then inferCallbackLambda sig param body
                    else inferExpr arg
                _ => inferExpr arg
        optName <- coreLift $ Map.get {value=String} argumentNameByIndices index
        maybe (pure ()) (doAddVariableType ty) $ nullableToMaybe optName
      where
        doAddVariableType : InferredType -> String -> Core ()
        doAddVariableType ty name = do
            addVariableType name ty
            case arg of
                NmLocal _ loc => do
                    let valueVariableName = jvmSimpleName loc
                    valueVariableIndex <- retrieveVariableIndex valueVariableName
                    when (index /= valueVariableIndex) $ createNewVariable "tailRecArg" ty
                _ => createNewVariable "tailRecArg" ty

    inferExprApp : {auto stateRef: Ref AsmState AsmState} -> NamedCExp -> Core InferredType
    inferExprApp app@(NmApp _ (NmRef _ (UN (Basic "$idrisTailRec"))) args) =
        case args of
            [] => pure IUnknown -- The type will not be used as it is in tail call position
            args@(_ :: argsTail) => do
                argumentNameByIndices <- coreLift $ Map.transpose $ variableIndices !(getScope 0)
                traverse_ (inferSelfTailCallParameter argumentNameByIndices) $
                  zip args [0 .. the Int $ cast $ length argsTail]
                pure IUnknown -- The type will not be used as it is in tail call position
    inferExprApp (NmApp fc (NmRef _ idrisName) args) = do
        let functionName = jvmName !getProgramName idrisName
        mFunctionType <- case runtimeClassFunctionType idrisName of
            Just helperType => pure (Just helperType)
            Nothing => findFunctionType functionName
        retType <- case mFunctionType of
            Just functionType => pure $ returnType functionType
            Nothing => if isRuntimeClassFunction idrisName
                         then pure inferredObjectType
                         else throw $ GenericMsg fc "Unknown type for function \{show functionName}"
        let calleeSlots = maybe [] parameterTypes mFunctionType
        declSigs <- fromMaybe [] . SortedMap.lookup (jvmSimpleName idrisName) <$> getCallbackSlotSigs
        inferredArgTypes <- inferAppArgs calleeSlots declSigs args
        -- Normalize slots before logging: spec routing (`rewriteSpecCalls`)
        -- matches logged parameter types against the spec signature EXACTLY,
        -- and spec signatures use Object for unrefined slots.  IUnknown maps
        -- to Object (a spec body's recursive call — whose con-case binders
        -- infer as IUnknown — would otherwise fail the match and recurse
        -- into the NATURAL variant, so only the first iteration ran
        -- specialised), and types the plan cannot narrow to (e.g. natural
        -- constructor classes) map to the callee's natural slot type so one
        -- such argument does not block a spec for the acceptable ones.
        narrowableClasses <- getConPlanNarrowableClasses
        let normalizedArgTypes = normalizeSiteArgTypes narrowableClasses inferredArgTypes
        -- Spec-return propagation (design doc §14).  If a registered spec of
        -- this callee matches the call's argument types, the call WILL be
        -- rewritten to that spec by `rewriteSpecCalls` (same parameter-type
        -- match), so this expression's runtime type is the spec's
        -- (possibly family-refined) return — not the natural Object return.
        -- Using it here is how a parametric producer's concrete-instantiation
        -- family interface (`Tree$F$I` for `mkTree$sp0(int)`) reaches the
        -- consumer's call-site log and earns the consumer a family-typed
        -- parameter spec.  Inference and emission agree: emission lowers the
        -- already-rewritten `f$sp0` head and reads the same refined type via
        -- `findFunctionType`.
        plan <- getSpecialisationPlan
        let effectiveRet = fromMaybe retType $ do
              specs <- SortedMap.lookup idrisName plan
              spec  <- find (\s => s.type.parameterTypes == normalizedArgTypes) specs
              pure spec.type.returnType
        updateState { callSiteLog $= ((fc, idrisName, MkInferredFunctionType effectiveRet normalizedArgTypes) :: ) }
        pure effectiveRet
    inferExprApp (NmApp _ inner@(NmApp _ lambdaVariable@(NmLocal _ var) [x]) [y]) = do
        -- Inference mirror of the arity-2 typed-apply emission: `f x y`
        -- (nested unary application) on a variable statically typed as a
        -- two-parameter callback interface invokes the typed `apply` in
        -- one call and yields the typed return.  Anything else replays
        -- the nested boxed path.
        varType <- inferExpr lambdaVariable
        case parseCallbackIfaceType varType of
          Just sig => if length sig.parameterTypes == 2
            then do
              ignore $ inferExpr x
              ignore $ inferExpr y
              pure sig.returnType
            else do
              ignore $ inferExprApp inner
              ignore $ inferExpr y
              pure IUnknown
          Nothing => do
            ignore $ inferExprApp inner
            ignore $ inferExpr y
            pure IUnknown
    inferExprApp (NmApp _ lambdaVariable@(NmLocal _ var) [arg]) = do
        -- Inference mirror of the typed-apply emission: applying a
        -- variable statically typed as an arity-1 callback interface
        -- yields the typed return; emission invokes the typed `apply`
        -- with the argument cast to the typed parameter.  Everything else
        -- (including a partial application of an arity-2 typed callback,
        -- which goes through the interface's default bridge) stays on
        -- the boxed `Function.apply` path.
        varType <- inferExpr lambdaVariable
        case parseCallbackIfaceType varType of
          Just sig => if length sig.parameterTypes == 1
            then do
              ignore $ inferExpr arg
              pure sig.returnType
            else do
              ignore $ inferExpr arg
              pure IUnknown
          Nothing => do
            ignore $ inferExpr arg
            pure IUnknown
    inferExprApp (NmApp _ lambdaVariable args) = do
        ignore $ inferExpr lambdaVariable
        traverse_ inferExpr args
        pure IUnknown
    inferExprApp _ = throw $ GenericMsg emptyFC "Not a function application"

    inferExprCon : {auto stateRef: Ref AsmState AsmState} -> FC -> Name -> ConInfo -> Maybe Int -> List NamedCExp -> Core InferredType
    inferExprCon fc name conInfo tag args = do
      inferredArgTypes <- traverse inferExpr args
      -- Normalize reference-typed slots to `inferredObjectType` before
      -- logging: `mkConSpecClassName` collapses every ref slot to "L", so
      -- two sites that differ only in their ref classes (e.g.
      -- `[int, IRef CONS]` vs `[int, IRef CONS$I$L]`) would yield the same
      -- spec class name but conflicting per-iteration `paramTypes`.  That
      -- breaks `preRegisterConstructorSpecs` (which builds the class
      -- descriptor from the first-seen paramTypes) and triggers a
      -- VerifyError when a later caller pushes the spec instance into a
      -- slot typed against the older descriptor.  Normalizing makes the
      -- spec's paramTypes stable across iterations.
      -- A field that the constructor's declaration types as a primitive is
      -- stored unboxed whether or not this site knows its argument to be
      -- one: emission unboxes the argument (`assembleConSpec`).  Sites
      -- then agree on one class for the constructor instead of each
      -- recording the fields it happened to know, and a constructor whose
      -- primitive fields are all declared is known to the plan from its
      -- first site.
      declaredSlots <- fromMaybe [] . SortedMap.lookup name <$> getDeclaredConSlots
      let observedArgTypes = map normalizeRef inferredArgTypes
      let normalizedArgTypes = if length declaredSlots == length observedArgTypes
            then zipWith declaredSlot observedArgTypes declaredSlots
            else observedArgTypes
      updateState { conSiteLog $= ((fc, name, conInfo, tag, normalizedArgTypes) :: ) }
      -- Return the IRef of the JVM class that `assembleCon` will actually
      -- emit at this site.  This is what drives function-spec discovery:
      -- a caller of `sumNumT (MkT 6 7 8)` should see `IRef MkT$I$I$I` as
      -- the arg type so a `sumNumT$sp(_, MkT$I$I$I)` variant can be
      -- registered.  Only return a class IRef when a spec matches (so the
      -- class is guaranteed live).  When no spec matches we fall back to
      -- `idrisObjectType` rather than the natural class IRef — the natural
      -- class may not be emitted (every other site might be specialised)
      -- and leaking its name into call-site types would cause
      -- NoClassDefFoundError on classes that don't exist at runtime.
      programName <- getProgramName
      conPlan <- getConSpecialisationPlan
      -- When a matching spec exists, prefer the TCon family interface
      -- (e.g. `Maybe$I`) over the concrete DCon spec class (`JUST$I`):
      -- it lets a call site's logged arg type cover both `Just`-spec
      -- and `Nothing`-natural instances at the family level, so
      -- function-spec routing through `rewriteSpecCalls` matches
      -- whichever sibling is emitted at runtime.  When the spec carries
      -- no `tconClassName` (Phase-1 lone-DCon case for RECORD types),
      -- fall back to the spec class itself.
      --
      -- Note: sibling DCons WITHOUT a matching spec (e.g. `Nil`, which
      -- has no slots) are NOT typed as the family interface here.  A
      -- polymorphic `Nil` can flow into many `List`-family contexts (Int,
      -- Char, …) and picking one family for it would falsely commit the
      -- caller to a specific instantiation — that's how cross-family
      -- ClassCast errors showed up during the v2 bring-up.  Instead, the
      -- sibling's natural class still `implements` every active family
      -- (via `computeNaturalToTConIfaces`), so once a call site is
      -- statically typed at the family (e.g. by the parent `Cons$I$L`'s
      -- recursive slot — Phase 2d), the sibling instance is acceptable
      -- without committing the construction site itself to a family.
      pure $ case lookupConSpec name normalizedArgTypes conPlan of
        Just spec => if spec.tconClassName /= ""
                       then IRef spec.tconClassName Interface []
                       else IRef spec.specClassName Class []
        Nothing => idrisObjectType
      where
        normalizeRef : InferredType -> InferredType
        normalizeRef ty = if isPrimitive ty then ty else inferredObjectType

        declaredSlot : (observed : InferredType) -> (declared : InferredType) -> InferredType
        declaredSlot observed declared = if isPrimitive observed then observed else declared

        slotMatch : InferredType -> InferredType -> Bool
        slotMatch spec arg =
          if isPrimitive spec then spec == arg
          else not (isPrimitive arg)

        lookupConSpec : Name -> List InferredType -> ConSpecialisationPlan
                     -> Maybe SpecialisedConstructor
        lookupConSpec n argTypes plan = do
          entries <- SortedMap.lookup n plan
          find (\sc => length sc.paramTypes == length argTypes
                       && all (uncurry slotMatch) (zip sc.paramTypes argTypes))
               entries

    inferExprCast : {auto stateRef: Ref AsmState AsmState} -> InferredType -> NamedCExp -> Core InferredType
    inferExprCast targetType expr = do
        ignore $ inferExpr expr
        pure targetType

    inferExprOp : {auto stateRef: Ref AsmState AsmState} -> PrimFn arity -> Vect arity NamedCExp -> Core InferredType
    inferExprOp (Add ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (Sub ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (Mul ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (Div ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (Mod ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (Neg ty) [x] = inferUnaryOp (getInferredType ty) x
    inferExprOp (ShiftL ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (ShiftR ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (BAnd ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (BOr ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (BXOr ty) [x, y] = inferBinaryOp (getInferredType ty) x y
    inferExprOp (LT ty) [x, y] = inferBoolOp x y
    inferExprOp (LTE ty) [x, y] = inferBoolOp x y
    inferExprOp (EQ ty) [x, y] = inferBoolOp x y
    inferExprOp (GT ty) [x, y] = inferBoolOp x y
    inferExprOp (GTE ty) [x, y] = inferBoolOp x y

    inferExprOp StrLength [x] = do
        ignore $ inferExpr x
        pure IInt
    inferExprOp StrHead [x] = do
        ignore $ inferExpr x
        pure IChar
    inferExprOp StrTail [x] = do
        ignore $ inferExpr x
        pure inferredStringType
    inferExprOp StrIndex [x, i] = do
        ignore $ inferExpr x
        ignore $ inferExpr i
        pure IChar
    inferExprOp StrCons [x, y] = do
        ignore $ inferExpr x
        ignore $ inferExpr y
        pure inferredStringType
    inferExprOp StrAppend [x, y] = inferBinaryOp inferredStringType x y
    inferExprOp StrReverse [x] = do
        ignore $ inferExpr x
        pure inferredStringType
    inferExprOp StrSubstr [offset, len, str] = do
        ignore $ inferExpr offset
        ignore $ inferExpr len
        ignore $ inferExpr str
        pure inferredStringType
    inferExprOp DoubleExp [x] = inferUnaryOp IDouble x
    inferExprOp DoubleLog [x] = inferUnaryOp IDouble x
    inferExprOp DoublePow [x, y] = inferBinaryOp IDouble x y
    inferExprOp DoubleSin [x] = inferUnaryOp IDouble x
    inferExprOp DoubleCos [x] = inferUnaryOp IDouble x
    inferExprOp DoubleTan [x] = inferUnaryOp IDouble x
    inferExprOp DoubleASin [x] = inferUnaryOp IDouble x
    inferExprOp DoubleACos [x] = inferUnaryOp IDouble x
    inferExprOp DoubleATan [x] = inferUnaryOp IDouble x
    inferExprOp DoubleSqrt [x] = inferUnaryOp IDouble x
    inferExprOp DoubleFloor [x] = inferUnaryOp IDouble x
    inferExprOp DoubleCeiling [x] = inferUnaryOp IDouble x

    inferExprOp (Cast ty1 ty2) [x] = inferExprCast (getInferredType ty2) x

    inferExprOp BelieveMe [a, b, x] = do
      ignore $ inferExpr a
      ignore $ inferExpr b
      ignore $ inferExpr x
      pure IUnknown
    inferExprOp Crash [_, msg] = do
      ignore $ inferExpr msg
      pure IUnknown
    inferExprOp op _ = throw $ GenericMsg emptyFC ("Unsupported primitive function " ++ show op)

export
%inline
emptyFunction : NamedCExp
emptyFunction = NmCrash emptyFC "uninitialized function"

showScopes : {auto stateRef: Ref AsmState AsmState} -> Int -> Core ()
showScopes n = do
    scope <- getScope n
    logAsm $ show scope
    when (n > 0) $ showScopes (n - 1)

delayNilArityExpr : FC -> (args: List Name) -> NamedCExp -> NamedCExp
delayNilArityExpr fc [] expr = NmDelay fc LLazy expr
delayNilArityExpr _ _ expr = expr

toNameFcDef : TailRec.Function -> (Name, FC, NamedDef)
toNameFcDef (MkFunction name fc args def) = (name, fc, MkNmFun args def)

logFunction : String -> Jname -> List Name -> NamedCExp -> (result: a) -> a
logFunction logPrefix name args expr result =
  if shouldDebugFunction name
    then log (logPrefix ++ " " ++ show name ++ ": " ++ show args ++ "\n" ++ showNamedCExp 0 expr) result
    else result

namespace TermType
  export
  getConstantType : Primitive.Constant -> InferredType
  getConstantType (I _) = IInt
  getConstantType WorldVal = IInt
  getConstantType (I8 _) = IInt
  getConstantType (I16 _) = IInt
  getConstantType (I32 _) = IInt
  getConstantType (I64 _) = ILong
  getConstantType (B8 _) = IInt
  getConstantType (B16 _) = IInt
  getConstantType (B32 _) = IInt
  getConstantType (B64 _) = ILong
  getConstantType (Ch _ ) = IInt
  getConstantType (Str _) = inferredStringType
  getConstantType (BI _) = inferredObjectType
  getConstantType (Db _) = IDouble
  getConstantType (PrT IntType    ) = IInt
  -- Integer values are Long-when-fits / BigInteger-otherwise, typed Object
  getConstantType (PrT IntegerType) = inferredObjectType
  getConstantType (PrT Int8Type   ) = IInt
  getConstantType (PrT Int16Type  ) = IInt
  getConstantType (PrT Int32Type  ) = IInt
  getConstantType (PrT Int64Type  ) = ILong
  getConstantType (PrT Bits8Type  ) = IInt
  getConstantType (PrT Bits16Type ) = IInt
  getConstantType (PrT Bits32Type ) = IInt
  getConstantType (PrT Bits64Type ) = ILong
  getConstantType (PrT StringType ) = inferredStringType
  getConstantType (PrT CharType   ) = IInt
  getConstantType (PrT DoubleType ) = IDouble
  getConstantType (PrT WorldType  ) = IInt

  getTypeTerm : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> Name -> Core (Maybe (Term []))
  getTypeTerm name = do
    defs <- get Ctxt
    Just gdef <- lookupCtxtExact name (gamma defs)
      | Nothing => pure Nothing
    ty <- normaliseSizeLimit defs 50 [] gdef.type
    Just <$> toFullNames ty

  showConType : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> ConInfo -> Name -> Core ()
  showConType conInfo name = do
    Just ty <- getTypeTerm name
      | Nothing => coreLift $ printLn $ "Missing type for " ++ show name
    coreLift $ printLn $ show name ++ "(" ++ show conInfo ++ ")" ++ ": " ++ show ty

  -- An enumeration is a data type whose constructors all carry the
  -- frontend's `ENUM` flag (`TTImp.ProcessData.calcEnum`: every
  -- constructor is nullary).  `Compiler.Opts.Constructor` already lowers
  -- such constructors to `B8`/`B16`/`B32` tags and their case trees to
  -- constant switches, so at the JVM level an enumeration value IS an
  -- int — only the declaration-driven signature still said Object, which
  -- boxed every `Ordering`-like result on the way out of a function and
  -- unboxed it again at every consumer.
  isEnumType : {auto c : Ref Ctxt Defs} -> Name -> Core Bool
  isEnumType tyName = do
    defs <- get Ctxt
    Just (TCon _ _ _ _ _ (Just dcons@(_ :: _)) _) <- lookupDefExact tyName (gamma defs)
      | _ => pure False
    allM (isEnumCon defs) dcons
   where
    isEnumFlag : DefFlag -> Bool
    isEnumFlag (ConType (ENUM _)) = True
    isEnumFlag _ = False

    isEnumCon : Defs -> Name -> Core Bool
    isEnumCon defs dcon = do
      Just gdef <- lookupCtxtExact dcon (gamma defs)
        | Nothing => pure False
      pure $ any isEnumFlag (flags gdef)

  getConstructorType : {auto c : Ref Ctxt Defs} -> Name -> Core InferredType
  getConstructorType name =
    if isBoolTySpec name then pure IInt
    else if name == preludetypes "Nat" then pure inferredObjectType
    else if !(isEnumType name) then pure IInt
    else pure inferredObjectType

  -- The type that a synonym such as `Key = Int` stands for, when that is a
  -- primitive type or a type constructor.  Normalising a declared type does
  -- not unfold a synonym which is private to another namespace, so it is
  -- still there by name.
  getSynonymType : {auto c : Ref Ctxt Defs} -> (fuel : Nat) -> Name -> Core InferredType
  getSynonymType Z _ = pure inferredObjectType
  getSynonymType (S fuel) name = do
    defs <- get Ctxt
    Just (PMDef _ [] (STerm _ rhs) _ _) <- lookupDefExact name (gamma defs)
      | _ => pure inferredObjectType
    case getFnArgs !(toFullNames rhs) of
      (PrimVal _ c, []) => pure (getConstantType c)
      (Ref _ Func synonym, []) => getSynonymType fuel synonym
      (Ref _ (TyCon {}) tyName, _) => getConstructorType tyName
      _ => pure inferredObjectType

  mutual
    getFnType' : {auto c : Ref Ctxt Defs} -> {vars : _} -> List InferredType -> Term vars -> List (Term vars) -> Core (List1 InferredType)
    getFnType' types (Ref _ Func synonym) [] = do
      synonymType <- getSynonymType 8 synonym
      pure (synonymType ::: types)
    getFnType' types (Ref _ _ tyName) args = do
      constructorType <- getConstructorType tyName
      pure (constructorType ::: types)
    getFnType' types (PrimVal _ c) [] = pure (getConstantType c ::: types)
    getFnType' types (Bind _ x (Pi _ count _ ty) sc) [] =
      if count == plusNeutral then getFnType (toList types) sc
      else do
        lambdaTypes <- getFnType [] ty
        case lambdaTypes of
          (jvmType ::: []) => getFnType (toList (jvmType ::: types)) sc
          xs => getFnType (inferredLambdaType :: toList types) sc
    getFnType' types term _ = pure (inferredObjectType ::: types)

    getFnType : {auto c : Ref Ctxt Defs} -> {vars : _} -> List InferredType -> Term vars -> Core (List1 InferredType)
    getFnType types term =
      let (fn, args) = getFnArgs term
      in getFnType' types fn args

  export
  getTermJvmType : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> Name -> Core (Maybe InferredFunctionType)
  getTermJvmType name = do
      Just term <- getTypeTerm name
        | Nothing => pure Nothing
      (ret ::: args) <- getFnType [] term
      pure $ Just $ MkInferredFunctionType ret (reverse args)

  erasedBinders : {vars : _} -> Nat -> Term vars -> List Nat
  erasedBinders position (Bind _ _ (Pi _ count _ _) sc) =
    if count == plusNeutral
      then position :: erasedBinders (S position) sc
      else erasedBinders (S position) sc
  erasedBinders _ _ = []

  -- The type of a function that is compiled with more parameters than its
  -- declaration has.  A function that returns `Core a`, `IO a` or another
  -- wrapper of a function type is compiled with the wrapped function's
  -- parameter merged into its own (`Compiler.Inline.mergeLambdas`): the
  -- declared parameters come first with their declared types, and the
  -- merged ones and the result are untyped.  The declared parameters are
  -- those the compiler keeps only when the erased binders of the type are
  -- exactly the arguments it erases; otherwise there is no telling which
  -- parameter is which.
  export
  getMergedTermJvmType : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> Name -> (arity : Nat)
                       -> Core (Maybe InferredFunctionType)
  getMergedTermJvmType name arity = do
      defs <- get Ctxt
      Just gdef <- lookupCtxtExact name (gamma defs)
        | Nothing => pure Nothing
      Just term <- getTypeTerm name
        | Nothing => pure Nothing
      (_ ::: args) <- getFnType [] term
      let declared = reverse args
      pure $ if length declared < arity && sort (NatSet.toList (eraseArgs gdef)) == erasedBinders 0 term
        then Just $ MkInferredFunctionType inferredObjectType
               (declared ++ replicate (arity `minus` length declared) inferredObjectType)
        else Nothing

  -- The primitive types that a data constructor's declaration gives its
  -- fields: one entry per field the compiler keeps, `Object` for a field of
  -- any other type.  `Nothing` when no field is declared as a primitive,
  -- for a constructor the compiler removes (a newtype), and when the erased
  -- binders of the type are not exactly the arguments the compiler erases,
  -- as the fields cannot be told apart then.
  export
  findConDeclaredSlots : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> Name
                       -> Core (Maybe (List InferredType))
  findConDeclaredSlots name = do
      defs <- get Ctxt
      Just gdef <- lookupCtxtExact name (gamma defs)
        | Nothing => pure Nothing
      let DCon _ _ Nothing = definition gdef
        | _ => pure Nothing
      Just term <- getTypeTerm name
        | Nothing => pure Nothing
      (_ ::: args) <- getFnType [] term
      let slots = map (\ty => if isPrimitive ty then ty else inferredObjectType) (reverse args)
      pure $ if any isPrimitive slots && sort (NatSet.toList (eraseArgs gdef)) == erasedBinders 0 term
        then Just slots
        else Nothing

  -- Declaration-driven callback-slot classification for higher-order
  -- specialisation: one CallbackSlot per unerased top-level parameter
  -- slot.  A concrete arity-1 or arity-2 function type with a primitive
  -- (the `(Int -> Int)` slot of `applyN`) is CallbackConcrete; a function
  -- type of arity 1 or 2 that doesn't pin a primitive — type variables
  -- like `a -> b` of `map` or `a -> b -> c` of `zipWith`, or
  -- all-reference types — is CallbackPoly with that arity (a typed
  -- signature may still be derived per-lambda by findLambdaCallbackSig);
  -- anything else is CallbackNone.
  export
  getTermCallbackSigs : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> Name
                      -> Core (List CallbackSlot)
  getTermCallbackSigs name = do
      Just term <- getTypeTerm name
        | Nothing => pure []
      walk term
    where
      -- An erased Pi binder inside a first-class function type still
      -- occupies a runtime application stage: a rank-2 argument like
      -- `(forall vs . Term vs -> Bool)` is coerced via a lambda that
      -- takes the erased argument FIRST and returns the real predicate
      -- (the caller applies it to an erased placeholder before the real
      -- argument).  Such a slot is therefore NOT an arity-1 callback —
      -- typing its outer stage as `Fn$…` would emit a primitive cast on
      -- a function value.  getFnType skips erased binders, so check for
      -- them separately and refuse the slot.
      hasErasedBinder : {vars : _} -> Term vars -> Bool
      hasErasedBinder (Bind _ _ (Pi _ count _ _) sc) =
        count == plusNeutral || hasErasedBinder sc
      hasErasedBinder _ = False

      walk : {vars : _} -> Term vars -> Core (List CallbackSlot)
      walk (Bind _ x (Pi _ count _ ty) sc) =
        if count == plusNeutral then walk sc
        else do
          slotTypes <- getFnType [] ty
          let slot = if hasErasedBinder ty
                       then CallbackNone
                       else case slotTypes of
                              (ret ::: params@(_ :: [])) =>
                                maybe (CallbackPoly 1) CallbackConcrete
                                  (mkCallbackSig (MkInferredFunctionType ret params))
                              (ret ::: params@(_ :: _ :: [])) =>
                                maybe (CallbackPoly 2) CallbackConcrete
                                  (mkCallbackSig (MkInferredFunctionType ret params))
                              _ => CallbackNone
          rest <- walk sc
          pure (slot :: rest)
      walk _ = pure []

  export
  showType : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> Name -> Core ()
  showType name = do
    let nameString = show name
    Just ty <- getTypeTerm name
      | Nothing => coreLift $ printLn $ "Missing type for " ++ nameString
    coreLift $ printLn $ "\{nameString}: \{show ty}"
    Just termJvmType <- getTermJvmType name
      | Nothing => coreLift $ printLn $ "Missing JVM type for " ++ nameString
    coreLift $ printLn $ "\{nameString}: \{show termJvmType}"

  -- Walk the binders of a DCon's type term to its result type, then return
  -- the head `Ref` — that's the parent type constructor.  Returns `Nothing`
  -- for non-DCon names or when the type is missing/unusual (e.g. erased).
  export
  findTConForDCon : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo}
                  -> Name -> Core (Maybe Name)
  findTConForDCon dconName = do
      Just term <- getTypeTerm dconName
        | Nothing => pure Nothing
      pure $ extractTCon term
    where
      extractTCon : {vars : _} -> Term vars -> Maybe Name
      extractTCon (Bind _ _ (Pi _ _ _ _) sc) = extractTCon sc
      extractTCon term =
        let (fn, _) = getFnArgs term
        in case fn of
          Ref _ _ tyName => Just tyName
          _ => Nothing

  -- Walk the binders of any name's type term to its result type, then
  -- return the head `Ref` — for a FUNCTION that's the type constructor of
  -- its return type (`Int -> Tree` -> `Tree`).  Used by the family-typed
  -- return-type refinement (`refineNaturalReturn` in Codegen.idr) as the
  -- soundness gate: when a producer's result is a single TCon `T`, every
  -- value it returns is a `T`, so the return may be typed as a family
  -- interface that every member of `T` implements.  `Nothing` when the
  -- type is missing or the result head isn't a `Ref` (type variable,
  -- function type, primitive).
  export
  getResultTypeCon : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo}
                   -> Name -> Core (Maybe Name)
  getResultTypeCon name = do
      Just term <- getTypeTerm name
        | Nothing => pure Nothing
      pure $ extractTCon term
    where
      extractTCon : {vars : _} -> Term vars -> Maybe Name
      extractTCon (Bind _ _ (Pi _ _ _ _) sc) = extractTCon sc
      extractTCon term =
        let (fn, _) = getFnArgs term
        in case fn of
          Ref _ _ tyName => Just tyName
          _ => Nothing

  -- Count the Pi binders of a TCon's type — its parameter+index arity
  -- (`Box : Type` -> 0, `WithBounds : Type -> Type` -> 1, `Vect : Nat ->
  -- Type -> Type` -> 2).  `refineNaturalReturn` (Codegen.idr) only refines
  -- a return type when this is 0: a non-parametric, non-indexed TCon has
  -- exactly ONE runtime instantiation, so the natural function, every spec
  -- that inherits its refined return via the call-site log, and every
  -- caller all agree on the single family/spec class.  A parametric TCon
  -- (`WithBounds ty`) can have a spec build a different instantiation
  -- (`MkBounded$I$I$L`) than the natural's refined return
  -- (`MkBounded$L$I$L`) — a `Bad return type` VerifyError.  `Nothing` when
  -- the type is missing.
  export
  getTypeConArity : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo}
                  -> Name -> Core (Maybe Nat)
  getTypeConArity name = do
      Just term <- getTypeTerm name
        | Nothing => pure Nothing
      pure $ Just $ countPis term
    where
      countPis : {vars : _} -> Term vars -> Nat
      countPis (Bind _ _ (Pi _ _ _ _) sc) = S (countPis sc)
      countPis _ = Z

  -- Look up all data constructors of a type constructor.  Returns the
  -- empty list when the name isn't a TCon or has no recorded datacons.
  export
  findDConsForTCon : {auto c : Ref Ctxt Defs} -> Name -> Core (List Name)
  findDConsForTCon tconName = do
      defs <- get Ctxt
      case !(lookupDefExact tconName (gamma defs)) of
        Just (TCon _ _ _ _ _ (Just dcons) _) => pure dcons
        _ => pure []

  -- Role of one (non-erased) DCon argument slot relative to its parent
  -- TCon:
  --   * `SlotRecursive` — the argument's type is the parent TCon applied
  --     to exactly the same telescope variables as the DCon's return
  --     type (`Node`'s subtrees; the instantiation check matters:
  --     `data T a = MkT a (T Int)` must NOT mark the second slot — its
  --     runtime value belongs to a different family instantiation).
  --   * `SlotBare ks` — the argument's type is a bare telescope variable
  --     that occupies the return-type spine positions `ks` (≥1 position;
  --     a list because GADT-style `MkD : a -> D a a` repeats a variable
  --     in the spine).  Observed slot types at such slots witness the
  --     TCon's type-argument instantiation.
  --   * `SlotOther` — anything else (concrete types, applications, …).
  public export
  data ConSlotRole = SlotRecursive | SlotBare (List Nat) | SlotOther

  -- Classify every non-erased argument slot of a DCon and report the
  -- parent TCon's parameter count (= return-type spine length).  Locals
  -- are compared by telescope binder position (depth - 1 -
  -- de-Bruijn-index), so the comparison is scope-independent.  Erased
  -- (0-multiplicity) binders are skipped to stay aligned with compiled
  -- `NmCon` argument lists, but still count toward binder depth.
  -- `Nothing` on any unusual shape: missing type, non-`Ref` head,
  -- non-`Local` spine arguments (indexed types like `Vect (S n) a`).
  export
  findConSlotRoles : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo}
                   -> Name -> Core (Maybe (Nat, List ConSlotRole))
  findConSlotRoles dconName = do
      Just term <- getTypeTerm dconName
        | Nothing => pure Nothing
      pure $ (\(_, retSpine, roles) => (length retSpine, roles)) <$> walk 0 term
    where
      -- Application-spine arguments as telescope binder positions; every
      -- argument must be a plain Local.
      spineBinders : {vars : _} -> (depth : Nat) -> List (Term vars) -> Maybe (List Nat)
      spineBinders depth [] = Just []
      spineBinders depth (Local _ _ idx _ :: rest) = do
        restBinders <- spineBinders depth rest
        if idx < depth
          then Just (minus depth (S idx) :: restBinders)
          else Nothing
      spineBinders _ _ = Nothing

      slotRole : {vars : _} -> (depth : Nat) -> Name -> List Nat -> Term vars -> ConSlotRole
      slotRole depth tcon retSpine ty =
        case getFnArgs ty of
          (Ref _ _ tyName, args) =>
            if tyName == tcon && spineBinders depth args == Just retSpine
              then SlotRecursive
              else SlotOther
          (Local _ _ idx _, []) =>
            if idx < depth
              then let binder = minus depth (S idx)
                       ks = findIndices (== binder) retSpine
                   in if isNil ks then SlotOther else SlotBare ks
              else SlotOther
          _ => SlotOther

      walk : {vars : _} -> (depth : Nat) -> Term vars
           -> Maybe (Name, List Nat, List ConSlotRole)
      walk depth (Bind _ _ (Pi _ count _ ty) sc) = do
        (tcon, retSpine, roles) <- walk (S depth) sc
        if count == plusNeutral
          then Just (tcon, retSpine, roles)
          else Just (tcon, retSpine, slotRole depth tcon retSpine ty :: roles)
      walk depth term =
        case getFnArgs term of
          (Ref _ _ tyName, args) => do
            spine <- spineBinders depth args
            Just (tyName, spine, [])
          _ => Nothing

  -- Per-slot recursion flags, kept for Phase 2d (`computeFieldTypes`).
  export
  findRecursiveConSlots : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo}
                        -> Name -> Core (Maybe (List Bool))
  findRecursiveConSlots dconName = do
      mRoles <- findConSlotRoles dconName
      pure $ (\(_, roles) => map isRecursive roles) <$> mRoles
    where
      isRecursive : ConSlotRole -> Bool
      isRecursive SlotRecursive = True
      isRecursive _ = False

optimizeTailRecursion : String -> (Name, FC, NamedDef) -> List (Name, FC, NamedDef)
optimizeTailRecursion programName (name, fc, (MkNmFun args body)) =
  let jname = jvmName programName name
      nilArityHandledExpr = delayNilArityExpr fc args body
      (splitExpr, extractedFunctions) = splitFunction jname args nilArityHandledExpr
      tailRecOptimizedExpr = runReader (jname, programName) $ markTailRecursion splitExpr
      tailRecOptimizedDef = (name, fc, MkNmFun args tailRecOptimizedExpr)
      extractedFunctionDefs = toNameFcDef <$> extractedFunctions
      optimizedDefs = tailRecOptimizedDef :: extractedFunctionDefs
  in logFunction "Unoptimized" jname args body optimizedDefs
optimizeTailRecursion _ nameFcDef = [nameFcDef]

-- After frontend inlining, distinct construction and call sites often share
-- one FC: every inlined `pure x` carries the FC of the `Right x` inside
-- `pure`'s definition.  The specialisation site logs (`conSiteLog`,
-- `callSiteLog`) are keyed by FC, so colliding sites can pick up each
-- other's inferred types — e.g. `pure $ partitionOpts opts` matching the
-- `(fc, Right, [int])` entry logged by a sibling `pure True` and getting
-- emitted as the int-slot `Right$I` spec, crashing in `Conversion.toInt`
-- at runtime.  Stamp a per-definition counter into the start column of
-- every NmCon/NmApp FC to make the keys site-unique: `getLineNumbers`
-- ignores start columns, so line-number debug info is unaffected.
-- Synthetic EmptyFC sites (e.g. from tail-recursion optimisation) are
-- lifted to virtual FCs carrying the counter.
markUniqueFc : Int -> FC -> (Int, FC)
markUniqueFc counter (MkFC origin (startLine, _) end) =
  (counter + 1, MkFC origin (startLine, counter) end)
markUniqueFc counter (MkVirtualFC origin (startLine, _) end) =
  (counter + 1, MkVirtualFC origin (startLine, counter) end)
markUniqueFc counter EmptyFC =
  (counter + 1, MkVirtualFC (Virtual Interactive) (0, counter) (0, 0))

mutual
  uniquifySiteFcs : Int -> NamedCExp -> (Int, NamedCExp)
  uniquifySiteFcs counter (NmLam fc x body) =
    let (c1, body') = uniquifySiteFcs counter body
    in (c1, NmLam fc x body')
  uniquifySiteFcs counter (NmLet fc x value body) =
    let (c1, value') = uniquifySiteFcs counter value
        (c2, body') = uniquifySiteFcs c1 body
    in (c2, NmLet fc x value' body')
  uniquifySiteFcs counter (NmApp fc f args) =
    -- Applied-lambda sentinel FCs from `splitFunction` are matched by
    -- equality in `getAppliedLambdaType` during inference — leave them as is.
    let (c1, fc') = if fc == appliedLambdaSwitchIndicator || fc == appliedLambdaLetIndicator
                      then (counter, fc)
                      else markUniqueFc counter fc
        (c2, f') = uniquifySiteFcs c1 f
        (c3, args') = uniquifySiteFcsList c2 args
    in (c3, NmApp fc' f' args')
  uniquifySiteFcs counter (NmCon fc name conInfo tag args) =
    let (c1, fc') = markUniqueFc counter fc
        (c2, args') = uniquifySiteFcsList c1 args
    in (c2, NmCon fc' name conInfo tag args')
  uniquifySiteFcs counter (NmOp fc op args) =
    let (c1, args') = uniquifySiteFcsVect counter args
    in (c1, NmOp fc op args')
  uniquifySiteFcs counter (NmExtPrim fc name args) =
    let (c1, args') = uniquifySiteFcsList counter args
    in (c1, NmExtPrim fc name args')
  uniquifySiteFcs counter (NmForce fc reason expr) =
    let (c1, expr') = uniquifySiteFcs counter expr
    in (c1, NmForce fc reason expr')
  uniquifySiteFcs counter (NmDelay fc reason expr) =
    let (c1, expr') = uniquifySiteFcs counter expr
    in (c1, NmDelay fc reason expr')
  uniquifySiteFcs counter (NmConCase fc sc alts def) =
    let (c1, sc') = uniquifySiteFcs counter sc
        (c2, alts') = uniquifySiteFcsConAlts c1 alts
        (c3, def') = uniquifySiteFcsMaybe c2 def
    in (c3, NmConCase fc sc' alts' def')
  uniquifySiteFcs counter (NmConstCase fc sc alts def) =
    let (c1, sc') = uniquifySiteFcs counter sc
        (c2, alts') = uniquifySiteFcsConstAlts c1 alts
        (c3, def') = uniquifySiteFcsMaybe c2 def
    in (c3, NmConstCase fc sc' alts' def')
  uniquifySiteFcs counter expr = (counter, expr)

  uniquifySiteFcsList : Int -> List NamedCExp -> (Int, List NamedCExp)
  uniquifySiteFcsList counter [] = (counter, [])
  uniquifySiteFcsList counter (x :: xs) =
    let (c1, x') = uniquifySiteFcs counter x
        (c2, xs') = uniquifySiteFcsList c1 xs
    in (c2, x' :: xs')

  uniquifySiteFcsVect : Int -> Vect n NamedCExp -> (Int, Vect n NamedCExp)
  uniquifySiteFcsVect counter [] = (counter, [])
  uniquifySiteFcsVect counter (x :: xs) =
    let (c1, x') = uniquifySiteFcs counter x
        (c2, xs') = uniquifySiteFcsVect c1 xs
    in (c2, x' :: xs')

  uniquifySiteFcsMaybe : Int -> Maybe NamedCExp -> (Int, Maybe NamedCExp)
  uniquifySiteFcsMaybe counter Nothing = (counter, Nothing)
  uniquifySiteFcsMaybe counter (Just x) =
    let (c1, x') = uniquifySiteFcs counter x
    in (c1, Just x')

  uniquifySiteFcsConAlts : Int -> List NamedConAlt -> (Int, List NamedConAlt)
  uniquifySiteFcsConAlts counter [] = (counter, [])
  uniquifySiteFcsConAlts counter (MkNConAlt name conInfo tag args expr :: rest) =
    let (c1, expr') = uniquifySiteFcs counter expr
        (c2, rest') = uniquifySiteFcsConAlts c1 rest
    in (c2, MkNConAlt name conInfo tag args expr' :: rest')

  uniquifySiteFcsConstAlts : Int -> List NamedConstAlt -> (Int, List NamedConstAlt)
  uniquifySiteFcsConstAlts counter [] = (counter, [])
  uniquifySiteFcsConstAlts counter (MkNConstAlt constant expr :: rest) =
    let (c1, expr') = uniquifySiteFcs counter expr
        (c2, rest') = uniquifySiteFcsConstAlts c1 rest
    in (c2, MkNConstAlt constant expr' :: rest')

uniquifyDefSiteFcs : (Name, FC, NamedDef) -> (Name, FC, NamedDef)
uniquifyDefSiteFcs (name, fc, MkNmFun args body) =
  (name, fc, MkNmFun args (snd $ uniquifySiteFcs 0 body))
uniquifyDefSiteFcs (name, fc, MkNmError expr) =
  (name, fc, MkNmError (snd $ uniquifySiteFcs 0 expr))
uniquifyDefSiteFcs def = def

-- CSE lifts shared literal lambdas into nil-arity functions (`csegen`),
-- so a callback slot sees `NmApp cse []` instead of the lambda and the
-- higher-order specialisation machinery can't type it (e.g. `foldl (+) 0
-- xs` boxes every accumulator step because `(+)` was lifted).  Inline
-- such a definition back when (a) it appears as a DIRECT argument of a
-- direct call and (b) its lambda derives a typed callback signature —
-- exactly the sites the machinery can use.  Allocation-neutral where no
-- spec fires: the inlined lambdas are non-capturing, and non-capturing
-- invokedynamic closures are constant-folded singletons.
getInlinableCallbackLambda : NamedDef -> Maybe NamedCExp
getInlinableCallbackLambda (MkNmFun [] lam@(NmLam _ p1 body)) =
  let derivable = case body of
        NmLam _ p2 inner => isJust (findLambdaCallbackSigN [p1, p2] inner)
                            || isJust (findLambdaCallbackSig p1 body)
        _ => isJust (findLambdaCallbackSig p1 body)
  in if derivable then Just lam else Nothing
getInlinableCallbackLambda _ = Nothing

buildCallbackLambdaMap : LazyList (Name, FC, NamedDef) -> SortedMap Name NamedCExp
buildCallbackLambdaMap defs = foldl add SortedMap.empty defs where
  add : SortedMap Name NamedCExp -> (Name, FC, NamedDef) -> SortedMap Name NamedCExp
  add acc (name, _, def) =
    maybe acc (\lam => SortedMap.insert name lam acc) (getInlinableCallbackLambda def)

inlineCallbackLambdas : SortedMap Name NamedCExp -> NamedCExp -> NamedCExp
inlineCallbackLambdas lambdas = go where
  mutual
    inlineArg : NamedCExp -> NamedCExp
    inlineArg arg@(NmApp _ (NmRef _ g) []) = fromMaybe arg (SortedMap.lookup g lambdas)
    inlineArg arg = go arg

    go : NamedCExp -> NamedCExp
    go (NmApp fc f@(NmRef _ _) args@(_ :: _)) = NmApp fc f (inlineArg <$> args)
    go (NmApp fc f args) = NmApp fc (go f) (go <$> args)
    go (NmLam fc x body) = NmLam fc x (go body)
    go (NmLet fc x val body) = NmLet fc x (go val) (go body)
    go (NmCon fc n ci tag args) = NmCon fc n ci tag (go <$> args)
    go (NmOp fc op args) = NmOp fc op (map go args)
    go (NmExtPrim fc n args) = NmExtPrim fc n (go <$> args)
    go (NmForce fc reason t) = NmForce fc reason (go t)
    go (NmDelay fc reason t) = NmDelay fc reason (go t)
    go (NmConCase fc sc alts def) = NmConCase fc (go sc) (goConAlt <$> alts) (go <$> def)
    go (NmConstCase fc sc alts def) = NmConstCase fc (go sc) (goConstAlt <$> alts) (go <$> def)
    go e = e

    goConAlt : NamedConAlt -> NamedConAlt
    goConAlt (MkNConAlt n ci tag args body) = MkNConAlt n ci tag args (go body)

    goConstAlt : NamedConstAlt -> NamedConstAlt
    goConstAlt (MkNConstAlt c body) = MkNConstAlt c (go body)

inlineCallbackLambdasDef : SortedMap Name NamedCExp -> (Name, FC, NamedDef) -> (Name, FC, NamedDef)
inlineCallbackLambdasDef lambdas (name, fc, MkNmFun args body) =
  (name, fc, MkNmFun args (inlineCallbackLambdas lambdas body))
inlineCallbackLambdasDef _ def = def

-- A hole in a program that is compiled anyway becomes a definition that
-- fails when it is used (`MkNmError`). No function is generated for such a
-- definition, so its failing expression replaces each reference to it. The
-- expression is closed, and arguments it is applied to are dropped.
buildErrorDefMap : LazyList (Name, FC, NamedDef) -> SortedMap Name NamedCExp
buildErrorDefMap defs = foldl add SortedMap.empty defs where
  add : SortedMap Name NamedCExp -> (Name, FC, NamedDef) -> SortedMap Name NamedCExp
  add acc (name, _, MkNmError expr) = SortedMap.insert name expr acc
  add acc _ = acc

inlineErrorDefs : SortedMap Name NamedCExp -> NamedCExp -> NamedCExp
inlineErrorDefs errorDefs = go where
  mutual
    go : NamedCExp -> NamedCExp
    go expr@(NmRef _ n) = fromMaybe expr (SortedMap.lookup n errorDefs)
    go (NmApp fc f@(NmRef _ n) args) =
      fromMaybe (NmApp fc f (go <$> args)) (SortedMap.lookup n errorDefs)
    go (NmApp fc f args) = NmApp fc (go f) (go <$> args)
    go (NmLam fc x body) = NmLam fc x (go body)
    go (NmLet fc x val body) = NmLet fc x (go val) (go body)
    go (NmCon fc n ci tag args) = NmCon fc n ci tag (go <$> args)
    go (NmOp fc op args) = NmOp fc op (map go args)
    go (NmExtPrim fc n args) = NmExtPrim fc n (go <$> args)
    go (NmForce fc reason t) = NmForce fc reason (go t)
    go (NmDelay fc reason t) = NmDelay fc reason (go t)
    go (NmConCase fc sc alts def) = NmConCase fc (go sc) (goConAlt <$> alts) (go <$> def)
    go (NmConstCase fc sc alts def) = NmConstCase fc (go sc) (goConstAlt <$> alts) (go <$> def)
    go e = e

    goConAlt : NamedConAlt -> NamedConAlt
    goConAlt (MkNConAlt n ci tag args body) = MkNConAlt n ci tag args (go body)

    goConstAlt : NamedConstAlt -> NamedConstAlt
    goConstAlt (MkNConstAlt c body) = MkNConstAlt c (go body)

inlineErrorDefsDef : SortedMap Name NamedCExp -> (Name, FC, NamedDef) -> (Name, FC, NamedDef)
inlineErrorDefsDef errorDefs (name, fc, MkNmFun args body) =
  (name, fc, MkNmFun args (inlineErrorDefs errorDefs body))
inlineErrorDefsDef _ def = def

-- `Compiler.TailRec` reuses one `TcContinue_<arity>` constructor name for
-- every continuation of that arity within a mutual tail-recursion group,
-- distinguishing continuations by tag alone.  The backend emits one class
-- per constructor NAME with the constructor id baked in as a per-class
-- constant, so a shared name with differing tags would collapse every
-- continuation onto the tag of whichever construction site was assembled
-- first.  Rename each occurrence to a per-tag name so every constructor
-- name maps to exactly one tag.
uniquifyTcContinueName : Name -> Maybe Int -> Name
uniquifyTcContinueName name@(UN (Basic rawName)) (Just tag) =
  if "TcContinue_" `isPrefixOf` rawName
    then UN (Basic (rawName ++ "_" ++ show tag))
    else name
uniquifyTcContinueName name _ = name

mutual
  uniquifyTcContinue : NamedCExp -> NamedCExp
  uniquifyTcContinue (NmLam fc x body) = NmLam fc x (uniquifyTcContinue body)
  uniquifyTcContinue (NmLet fc x val body) = NmLet fc x (uniquifyTcContinue val) (uniquifyTcContinue body)
  uniquifyTcContinue (NmApp fc f args) = NmApp fc (uniquifyTcContinue f) (uniquifyTcContinue <$> args)
  uniquifyTcContinue (NmCon fc n ci tag args) =
    NmCon fc (uniquifyTcContinueName n tag) ci tag (uniquifyTcContinue <$> args)
  uniquifyTcContinue (NmOp fc op args) = NmOp fc op (map uniquifyTcContinue args)
  uniquifyTcContinue (NmExtPrim fc n args) = NmExtPrim fc n (uniquifyTcContinue <$> args)
  uniquifyTcContinue (NmForce fc reason t) = NmForce fc reason (uniquifyTcContinue t)
  uniquifyTcContinue (NmDelay fc reason t) = NmDelay fc reason (uniquifyTcContinue t)
  uniquifyTcContinue (NmConCase fc sc alts def) =
    NmConCase fc (uniquifyTcContinue sc) (uniquifyTcContinueConAlt <$> alts)
      (uniquifyTcContinue <$> def)
  uniquifyTcContinue (NmConstCase fc sc alts def) =
    NmConstCase fc (uniquifyTcContinue sc) (uniquifyTcContinueConstAlt <$> alts)
      (uniquifyTcContinue <$> def)
  uniquifyTcContinue e = e

  uniquifyTcContinueConAlt : NamedConAlt -> NamedConAlt
  uniquifyTcContinueConAlt (MkNConAlt n ci tag args body) =
    MkNConAlt (uniquifyTcContinueName n tag) ci tag args (uniquifyTcContinue body)

  uniquifyTcContinueConstAlt : NamedConstAlt -> NamedConstAlt
  uniquifyTcContinueConstAlt (MkNConstAlt c body) = MkNConstAlt c (uniquifyTcContinue body)

uniquifyTcContinueDef : (Name, FC, NamedDef) -> (Name, FC, NamedDef)
uniquifyTcContinueDef (name, fc, MkNmFun args body) =
  (name, fc, MkNmFun args (uniquifyTcContinue body))
uniquifyTcContinueDef def = def

-- Fusion of two mutually tail-recursive functions into one loop.
--
-- A function and the case block it scrutinises (or any other pair that only
-- tail-call each other) form a tail-call group of two. When one of them is
-- small, its body replaces the tail calls to it in the other; its own tail
-- calls back then are self tail calls, which compile to a jump. The pair
-- runs as a loop in one method, with no stack growth and no trampoline,
-- however long it runs. The inlined function keeps its definition for any
-- other caller; it no longer takes part in a cycle.
namespace TailCallFusion
  -- The size of the inlined function, and of all its copies in the host, in
  -- expression nodes. Method size decides what the JIT inlines and compiles.
  maxCalleeSize : Nat
  maxCalleeSize = 150

  maxInlinedSize : Nat
  maxInlinedSize = 300

  children : NamedCExp -> List NamedCExp
  children (NmLam _ _ sc) = [sc]
  children (NmLet _ _ value sc) = [value, sc]
  children (NmApp _ f args) = f :: args
  children (NmCon _ _ _ _ args) = args
  children (NmOp _ _ args) = toList args
  children (NmExtPrim _ _ args) = args
  children (NmForce _ _ t) = [t]
  children (NmDelay _ _ t) = [t]
  children (NmConCase _ sc alts def) =
    sc :: map (\(MkNConAlt _ _ _ _ body) => body) alts ++ toList def
  children (NmConstCase _ sc alts def) =
    sc :: map (\(MkNConstAlt _ body) => body) alts ++ toList def
  children _ = []

  nodeCount : NamedCExp -> Nat
  nodeCount expr = S (foldl (\acc, child => acc + nodeCount child) 0 (children expr))

  hasSelfTailCall : NamedCExp -> Bool
  hasSelfTailCall (NmRef _ name) = name == idrisTailRecName
  hasSelfTailCall expr = any hasSelfTailCall (children expr)

  -- The tail calls an expression makes to a function, as argument counts
  tailCallsTo : Name -> NamedCExp -> List Nat
  tailCallsTo name (NmLet _ _ _ sc) = tailCallsTo name sc
  tailCallsTo name (NmApp _ (NmRef _ f) args) = if f == name then [length args] else []
  tailCallsTo name (NmConCase _ _ alts def) =
    concatMap (\(MkNConAlt _ _ _ _ body) => tailCallsTo name body) alts ++ concatMap (tailCallsTo name) def
  tailCallsTo name (NmConstCase _ _ alts def) =
    concatMap (\(MkNConstAlt _ body) => tailCallsTo name body) alts ++ concatMap (tailCallsTo name) def
  tailCallsTo _ _ = []

  mapTailCalls : Monad m => (NamedCExp -> m NamedCExp) -> NamedCExp -> m NamedCExp
  mapTailCalls f (NmLet fc x value sc) = NmLet fc x value <$> mapTailCalls f sc
  mapTailCalls f (NmConCase fc sc alts def) =
    pure $ NmConCase fc sc
      !(traverse (\(MkNConAlt n ci tag args body) => MkNConAlt n ci tag args <$> mapTailCalls f body) alts)
      !(traverse (mapTailCalls f) def)
  mapTailCalls f (NmConstCase fc sc alts def) =
    pure $ NmConstCase fc sc
      !(traverse (\(MkNConstAlt c body) => MkNConstAlt c <$> mapTailCalls f body) alts)
      !(traverse (mapTailCalls f) def)
  mapTailCalls f expr = f expr

  -- Every variable of the inlined function gets a name of its own at each
  -- place it is inlined, so that it cannot clash with the host's variables.
  -- A function is closed: all its local references are to its own binders.
  renameLocals : (Name -> Name) -> NamedCExp -> NamedCExp
  renameLocals rename = go where
    go : NamedCExp -> NamedCExp
    go (NmLocal fc x) = NmLocal fc (rename x)
    go (NmLam fc x sc) = NmLam fc (rename x) (go sc)
    go (NmLet fc x value sc) = NmLet fc (rename x) (go value) (go sc)
    go (NmApp fc f args) = NmApp fc (go f) (go <$> args)
    go (NmCon fc n ci tag args) = NmCon fc n ci tag (go <$> args)
    go (NmOp fc op args) = NmOp fc op (map go args)
    go (NmExtPrim fc n args) = NmExtPrim fc n (go <$> args)
    go (NmForce fc reason t) = NmForce fc reason (go t)
    go (NmDelay fc reason t) = NmDelay fc reason (go t)
    go (NmConCase fc sc alts def) =
      NmConCase fc (go sc)
        ((\(MkNConAlt n ci tag args body) => MkNConAlt n ci tag (rename <$> args) (go body)) <$> alts)
        (go <$> def)
    go (NmConstCase fc sc alts def) =
      NmConstCase fc (go sc) ((\(MkNConstAlt c body) => MkNConstAlt c (go body)) <$> alts) (go <$> def)
    go expr = expr

  inlinedName : (site : Int) -> Name -> Name
  inlinedName site name =
    if name == extractedMethodArgumentName
      then name -- the backend recognises this parameter by name
      else UN $ Basic ("$fused" ++ show site ++ "$" ++ jvmSimpleName name)

  fuse : (host : TcFunction) -> (callee : TcFunction) -> NamedCExp
  fuse host callee = evalState 0 (mapTailCalls inlineCall host.exp) where
    backToHost : NamedCExp -> Identity NamedCExp
    backToHost expr@(NmApp fc (NmRef nameFc f) args) =
      pure $ if f == host.name then NmApp fc (NmRef nameFc idrisTailRecName) args else expr
    backToHost expr = pure expr

    inlineCall : NamedCExp -> State Int NamedCExp
    inlineCall expr@(NmApp fc (NmRef _ f) args) =
      if f /= callee.name then pure expr else do
        site <- get
        put (site + 1)
        let rename = inlinedName site
        let body = runIdentity $ mapTailCalls backToHost (renameLocals rename callee.exp)
        pure $ foldr (\(param, arg), sc => NmLet fc (rename param) arg sc) body (zip callee.args args)
    inlineCall expr = pure expr

  canFuse : (host : TcFunction) -> (callee : TcFunction) -> Bool
  canFuse host callee =
    let calls = tailCallsTo callee.name host.exp
        calleeSize = nodeCount callee.exp
    in not (hasSelfTailCall callee.exp)
         && calleeSize <= maxCalleeSize
         && length calls * calleeSize <= maxInlinedSize
         && all (== length callee.args) calls
         && all (== length host.args) (tailCallsTo host.name callee.exp)

  fusePair : TcGroup -> Maybe (Name, NamedCExp)
  fusePair group = case values group.functions of
    [first, second] =>
      let (smaller, larger) = if the Nat (nodeCount first.exp) <= nodeCount second.exp then (first, second) else (second, first)
      in if canFuse larger smaller then Just (larger.name, fuse larger smaller)
         else if canFuse smaller larger then Just (smaller.name, fuse smaller larger)
         else Nothing
    _ => Nothing

  export
  fuseTailCallPairs : List (Name, FC, NamedDef) -> List (Name, FC, NamedDef)
  fuseTailCallPairs defs =
    let functions = mapMaybe function defs
        fused = SortedMap.fromList $ mapMaybe fusePair (tailCallGroups functions)
    in if null fused then defs else map (replaceBody fused) defs
    where
      function : (Name, FC, NamedDef) -> Maybe (Name, FC, List Name, NamedCExp)
      function (name, fc, MkNmFun args body) = Just (name, fc, args, body)
      function _ = Nothing

      replaceBody : SortedMap Name NamedCExp -> (Name, FC, NamedDef) -> (Name, FC, NamedDef)
      replaceBody fused def@(name, fc, MkNmFun args _) =
        maybe def (\body => (name, fc, MkNmFun args body)) (lookup name fused)
      replaceBody _ def = def

export
optimize : String -> LazyList (Name, FC, NamedDef) -> LazyList (Name, FC, NamedDef)
optimize programName allDefs =
  let errorDefs = buildErrorDefMap allDefs
      allDefs = if null errorDefs then allDefs else inlineErrorDefsDef errorDefs <$> allDefs
      callbackLambdas = buildCallbackLambdaMap allDefs
      inlinedDefs = inlineCallbackLambdasDef callbackLambdas <$> allDefs
      tailRecOptimizedDefs = concatMap (Lazy.fromList . optimizeTailRecursion programName) inlinedDefs
      tailCallOptimizedDefs = TailRec.functions tailRecLoopFunctionName $
        fuseTailCallPairs (toList tailRecOptimizedDefs)
  in uniquifyDefSiteFcs . uniquifyTcContinueDef . toNameFcDef <$> fromList tailCallOptimizedDefs

getArity : InferredFunctionType -> Nat
getArity (MkInferredFunctionType _ args) = length args

export
padParams : Nat -> List InferredType -> List InferredType
padParams arity paramTypes = paramTypes ++ replicate (arity `minus` length paramTypes) inferredObjectType

export
getInitialFunctionType : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> {auto stateRef: Ref AsmState AsmState} -> Name -> NamedDef -> Core InferredFunctionType
getInitialFunctionType idrisName (MkNmFun args expr) = do
  let arity = length args
  -- The direct variant of a member of a tail-call group counts its calls in
  -- a trailing int parameter (`Compiler.TailRec`)
  let parameterTypes = if isTcDirectName idrisName
        then replicate (pred arity) inferredObjectType ++ [IInt]
        else replicate arity inferredObjectType
  let runtimeType = MkInferredFunctionType inferredObjectType parameterTypes
  maybeTermType <- TermType.getTermJvmType idrisName
  case maybeTermType of
    Just termType =>
      if arity == getArity termType then pure termType
        else fromMaybe runtimeType <$> TermType.getMergedTermJvmType idrisName arity
    Nothing => pure runtimeType
getInitialFunctionType _ _ = do
  name <- getRootMethodName
  throw $ GenericMsg emptyFC "Not a function \{show name}"

{-initialFunctionType could be either initial generic types based on arity or it was provided during specialization-}
export
inferFunctionType : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> {auto stateRef: Ref AsmState AsmState} -> Maybe InferredFunctionType -> NamedDef -> Core ()
inferFunctionType Nothing (MkNmFun _ _) = do
  name <- getRootMethodName
  throw $ GenericMsg emptyFC ("Missing function type for \{show name}")
inferFunctionType (Just initialFunctionType) (MkNmFun args expr) = do
  let arity = length args
  scopes <- coreLift $ ArrayList.new {elemTy=Scope}
  jname <- getRootMethodName
  let function = MkFunction jname initialFunctionType (subtyping scopes) 0 expr
  setCurrentFunction function
  coreLift $ addFunction jname function
  resetScope
  resetCallSiteLog
  setInferredReturnType IUnknown
  scopeIndex <- newScopeIndex
  (lineStart, lineEnd) <- getScopeLines expr
  allVariableTypes <- coreLift $ Map.newTreeMap {key=Int} {value=InferredType}
  allVariableIndices <- coreLift $ Map.newTreeMap {key=String} {value=Int}
  let arity = length args
  let arityInt = the Int $ cast arity
  let argumentNames = jvmSimpleName <$> args
  argIndices <- coreLift $ getArgumentIndices arityInt argumentNames
  argumentTypesByName <- coreLift $ Map.fromList $ zip argumentNames (parameterTypes initialFunctionType)
  let retType = returnType initialFunctionType
  let functionScope =
      MkScope scopeIndex Nothing argumentTypesByName allVariableTypes argIndices
          allVariableIndices retType arityInt (lineStart, lineEnd) ("", "") []
  saveScope functionScope
  when (shouldDebugFunction jname) $ showScopes 0

inferFunctionType _ (MkNmForeign foreignDescriptors argumentTypes returnType) =
  inferForeign emptyFC foreignDescriptors argumentTypes returnType
inferFunctionType _ (MkNmError expr) = inferFunctionType (Just $ MkInferredFunctionType inferredObjectType []) (MkNmFun [] expr)
inferFunctionType _ _ = pure ()

-- Rewrite each `NmApp (NmRef _ orig) args` in the body whose FC has a logged
-- inferred type and whose `orig` has a matching $sp variant in the plan to
-- `NmApp (NmRef _ spec) args'`.  Pure function: walks the tree, recursing into
-- every subexpression and rebuilding it.  See callers in `inferDef`.
rewriteSpecCalls : List (FC, Name, InferredFunctionType) -> SpecialisationPlan
                -> NamedCExp -> NamedCExp
rewriteSpecCalls log plan = go where
  lookupSiteType : FC -> Name -> Maybe InferredFunctionType
  lookupSiteType targetFc targetName =
    (\(_, _, ty) => ty) <$> find (\(fc, n, _) => fc == targetFc && n == targetName) log

  mutual
    go : NamedCExp -> NamedCExp
    go (NmApp fc (NmRef nfc orig) args) =
      let args'  = go <$> args
          chosen = fromMaybe orig $ do
                     -- most callees have no specs: check that before searching the log
                     specs  <- SortedMap.lookup orig plan
                     fnType <- lookupSiteType fc orig
                     spec   <- find (\s => s.type.parameterTypes == fnType.parameterTypes) specs
                     pure spec.name
      in NmApp fc (NmRef nfc chosen) args'
    go (NmApp fc f args) = NmApp fc (go f) (go <$> args)
    go (NmLam fc x body) = NmLam fc x (go body)
    go (NmLet fc x val body) = NmLet fc x (go val) (go body)
    go (NmCon fc n ci tag args) = NmCon fc n ci tag (go <$> args)
    go (NmOp fc op args) = NmOp fc op (map go args)
    go (NmExtPrim fc n args) = NmExtPrim fc n (go <$> args)
    go (NmForce fc reason t) = NmForce fc reason (go t)
    go (NmDelay fc reason t) = NmDelay fc reason (go t)
    go (NmConCase fc sc alts def) =
      NmConCase fc (go sc) (goConAlt <$> alts) (go <$> def)
    go (NmConstCase fc sc alts def) =
      NmConstCase fc (go sc) (goConstAlt <$> alts) (go <$> def)
    go e = e

    goConAlt : NamedConAlt -> NamedConAlt
    goConAlt (MkNConAlt n ci tag args body) = MkNConAlt n ci tag args (go body)

    goConstAlt : NamedConstAlt -> NamedConstAlt
    goConstAlt (MkNConstAlt c body) = MkNConstAlt c (go body)

-- Infers the types of the current function's body. `mergeScopes` also
-- gives every scope the variables of its enclosing scopes, which only the
-- assembly of the function reads: the passes that infer a function to learn
-- its type and its call sites (the specialisation plan, liveness) leave it
-- out. It walks the chain of enclosing scopes from every scope and was a
-- sixth of code generation time for a self-hosting build.
inferDefWith : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> {auto stateRef: Ref AsmState AsmState}
             -> (mergeScopes : Bool) -> Core ()
inferDefWith mergeScopes = do
    jname <- getRootMethodName
    Just function <- findFunction jname
      | Nothing => throw (GenericMsg emptyFC ("Unable to find function \{show jname}"))
    let expr = optimizedBody function
    if isForeign expr
      then pure ()
      else do
        when (shouldDebugFunction jname) $ coreLift $ printLn "Optimized: \{showNamedCExp 0 expr}"
        setCurrentFunction function
        resetScope
        size <- coreLift $ Collection.size {elemTy=Scope, obj=Collection Scope} $ believe_me (scopes function)
        setScopeCounter size
        -- Capture the body's inferred return type (otherwise discarded) so
        -- family-typed return refinement can use it — it already reflects the
        -- spec plan via inferExprApp, covering pass-through producers
        -- (`f x = g x`) the construction-site scan can't see.
        bodyReturnType <- inferExpr expr
        setInferredReturnType bodyReturnType
        when mergeScopes updateScopeVariableTypes
        -- Rewire any call site whose inferred argument types match a $sp
        -- variant from the plan.  Persists the rewritten body BOTH on the
        -- current AsmState AND in the global function map — assembleDefinition
        -- calls `loadFunction` which re-reads from the global map, so updating
        -- only the AsmState would be silently discarded.
        log  <- callSiteLog <$> getState
        plan <- getSpecialisationPlan
        let rewritten = rewriteSpecCalls log plan expr
        when (shouldDebugFunction jname) $ coreLift $
          printLn "[rewritten] \{show jname}: \{showNamedCExp 0 rewritten}"
        let function' = { optimizedBody := rewritten } function
        setCurrentFunction function'
        coreLift $ addFunction jname function'
        when (shouldDebugFunction jname) $ showScopes (scopeCounter !getState - 1)

||| Infers the current function for assembly
export
inferDef : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> {auto stateRef: Ref AsmState AsmState} -> Core ()
inferDef = inferDefWith True

||| Infers the current function for its type and call sites only: it cannot be assembled afterwards
export
inferDefTypes : {auto c : Ref Ctxt Defs} -> {auto s : Ref Syn SyntaxInfo} -> {auto stateRef: Ref AsmState AsmState} -> Core ()
inferDefTypes = inferDefWith False
