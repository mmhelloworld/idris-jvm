||| Tail-call optimization.
|||
||| Here is a lengthy explanation how this works at the
||| moment. Assume the following call graph of functions f1,f2,f3,f4 all
||| calling each other in tail call position:
|||
||| ```
|||       ------------ f2 ---- f4 (result)
|||      /          /     \
||| f1 ---- f1     /       -- f1
|||      \        /
|||       -- f3 --
||| ```
|||
||| First, a directed graph of all toplevel function calls
||| (incoming and outgoing) in tail-call position is created:
|||
||| ```idris
||| MkCallGraph $ fromList [(f1,[f1,f2,f3]),(f2,[f1,f4]),(f3,[f2])]
|||             $ fromList [(f1,[f1,f2]),(f2,[f1,f3]),(f3,[f1]),(f4,[f2])]
||| ```
|||
||| Mutually tail-recursive functions form a strongly connected
||| component in such a call graph: There is a (directed) path from every function
||| to every other function. Tarjan's algorithm is used to identify
||| these strongly connected components and grouping them in
||| a `List` of `List1`s.
|||
||| A tail-recursive group of functions is now converted to an imperative
||| loop as follows: Let `obj={h:_, a1:_, a2:_, ...}`
||| be a Javascript object consisting
||| of a tag `h` and arguments `a1`,`a2`,... . `h` indicates, whether `obj.a1`
||| contains the result of the computation (`h = 0`) or describes
||| a continuation indicating the next function to be invoked, in which
||| case fields `a1`,`a2`,... are the function's arguments.
||| together with the necessary arguments. The group of mutually
||| recursive functions is now converted to a single switch statement
||| where each branch corresponds to one of the function.
||| Each function will be changed in such a way that instead of
||| (recursively) calling another function in its group it will return
||| a new object `{h:_, a1:_, ...}` with `h` indicating the next
||| function to call (the next branch to choose in the `switch`
||| statement and `a1`,`a2`,... being the next function's set of
||| arguments. The function and initial argument object will then
||| be passed to toplevel function `__tailRec`, which loops
||| until the object signals that we have arrived at a result.
|||
||| Here is an example of two mutually tail-recursive functions
||| together with the generated tail-call optimized code.
|||
||| Original version:
|||
||| ```javascript
||| function isEven(arg){
|||   switch (arg) {
|||     case 0  : return 1;
|||     default : return isOdd(arg - 1);
|||   }
||| }
|||
||| function isOdd(arg){
|||   switch (arg) {
|||     case 0  : return 0;
|||     default : return isEven(arg - 1);
|||   }
||| }
||| ```
|||
||| The above gets converted to code similar to
||| the following.
|||
||| ```javascript
||| function tcOpt(arg) {
|||   switch(arg.h) {
|||   // former function isEven
|||   case 1: {
|||     switch (arg.a1) {
|||       case 0  : return {h: 0, a1: 1};
|||       default : return {h: 2, a1: arg.a1 - 1};
|||     }
|||   }
|||   // former function isOdd
|||   case 2: {
|||     switch (a1) {
|||       case 0  : return {h: 0, a1: 0};
|||       default : return {h: 1, a1: arg.a1 - 1};
|||     }
|||   }
||| }
|||
||| function isEven(arg){
|||   return __tailRec(tcOpt,{h: 1, a1: arg})
||| }
|||
||| function isOdd(arg){
|||   return __tailRec(tcOpt,{h: 2, a1: arg})
||| }
||| ```
|||
||| Finally, `__tailRec` is implemented as follows:
|||
||| ```javascript
|||   function __tailRec(f,ini) {
|||     let obj = ini;
|||     while(true){
|||       switch(obj.h){
|||         case 0: return obj.a1;
|||         default: obj = f(obj);
|||       }
|||     }
|||   }
||| ```
|||
||| While the above example is in Javascript, this module operates
||| on `NamedCExp` exclusively, so it might be used with any backend
||| where the things described above can be expressed.
module Compiler.TailRec

import Data.List1
import Data.SortedSet
import Data.String
import Data.Vect
import Data.SortedMap as M
import Libraries.Data.Graph
import Core.CompileExpr
import Core.Context

--------------------------------------------------------------------------------
--          Utilities
--------------------------------------------------------------------------------

-- indices of a list starting at 1
indices : List a -> List Int
indices as = [1 .. cast (length as)]

zipWithIndices : List a -> List (Int,a)
zipWithIndices as = zip (indices as) as

--------------------------------------------------------------------------------
--          Tailcall Graph
--------------------------------------------------------------------------------

||| A (toplevel) function in a group of mutually tail recursive functions.
public export
record TcFunction where
  constructor MkTcFunction
  ||| Function's name
  name  : Name

  ||| Function's index in its tail call group
  ||| This is used to decide on which branch to choose in
  ||| the next iteration
  index : Int

  ||| Argument list
  args  : List Name

  ||| Function's definition
  exp   : NamedCExp

  fc : FC

||| A group of mutually tail recursive toplevel functions.
public export
record TcGroup where
  constructor MkTcGroup
  ||| Index of the group. This is used to generate a uniquely
  ||| named tail call optimized toplevel function.
  index     : Int

  ||| Set of mutually recursive functions.
  functions : SortedMap Name TcFunction

export
idrisTailRecName : Name
idrisTailRecName = UN $ Basic "$idrisTailRec"

-- tail calls made from an expression
tailCalls : NamedCExp -> SortedSet Name
tailCalls (NmLet _ _ _ z) = tailCalls z
tailCalls (NmApp _ (NmRef _ x) _) = if x == idrisTailRecName then empty else singleton x
tailCalls (NmConCase fc sc xs x) =
  concatMap (\(MkNConAlt _ _ _ _ x) => tailCalls x) xs <+>
  concatMap tailCalls x
tailCalls (NmConstCase fc sc xs x) =
  concatMap (\(MkNConstAlt _ x) => tailCalls x) xs <+>
  concatMap tailCalls x
tailCalls _ = empty

-- Checks if a `List1` of functions actually has any tail recursive
-- function calls and needs to be optimized.
-- In case of a larger group (more than one element)
-- the group contains tailcalls by construction. In case
-- of a single function, we need to check that at least one
-- outgoing tailcall goes back to the function itself.
-- We use the given mapping from `Name` to set of names
-- called in tail position to verify this.
hasTailCalls : SortedMap Name (SortedSet Name) -> List1 Name -> Bool
hasTailCalls g (x ::: Nil) = maybe False (contains x) $ lookup x g
hasTailCalls _ _           = True

-- Given a strongly connected group of functions, plus
-- a unique index, convert them to the `TcGroup` they belong to.
toGroup :  SortedMap Name (Name, FC, List Name, NamedCExp)
        -> (Int,List1 Name)
        -> TcGroup
toGroup funMap (groupIndex,functions) =
  let ns    = zipWithIndices $ forget functions
   in MkTcGroup groupIndex . fromList $ mapMaybe fun ns
  where fun : (Int,Name) -> Maybe (Name,TcFunction)
        fun (fx, n) = do
          (_, fc, args, exp) <- lookup n funMap
          pure (n,MkTcFunction n fx args exp fc)

-- Returns the connected components of the tail call graph
-- of a set of toplevel function definitions.
-- Every `TcGroup` consists of a set of mutually tail-recursive functions.
export
tailCallGroups :  List (Name, FC, List Name, NamedCExp) -> List TcGroup
tailCallGroups funs =
  let funMap = M.fromList $ map (\(name, fc, args, exp) => (name, (name, fc, args, exp))) funs
      graph  = map (\(_, _, _, x) => tailCalls x) funMap
      groups = filter (hasTailCalls graph) $ tarjan graph
   in map (toGroup funMap) (zipWithIndices groups)

--------------------------------------------------------------------------------
--          Converting tail call groups to expressions
--------------------------------------------------------------------------------

public export
record Function where
  constructor MkFunction
  name : Name
  fc: FC
  args : List Name
  body : NamedCExp

tcFunction : Int -> Name
tcFunction = MN "$tcOpt"

tcArgName : Name
tcArgName = MN "$a" 0

-- A frame (Runtime.TcFrame) carries a pending call into a group across an
-- unwinding of the stack: `fn` selects the group member to call and the
-- argument slots hold its arguments. The helpers below are static methods on
-- the runtime class, so they resolve by name without any backend support and
-- stay monomorphic (one frame class program-wide).
tcRuntimeHelper : String -> Name
tcRuntimeHelper fn = NS (mkNamespace "io.github.mmhelloworld.idrisjvm.runtime.Runtime") (UN $ Basic fn)

tcHelperApp : String -> List NamedCExp -> NamedCExp
tcHelperApp fn args = NmApp EmptyFC (NmRef EmptyFC (tcRuntimeHelper fn)) args

tcIntLit : Int -> NamedCExp
tcIntLit value = NmPrimVal EmptyFC (I value)

-- Store a function index and its arguments into the frame, returning the
-- frame. Built by nesting (each helper returns the frame) so no value is
-- discarded: `tcSetFn(tcSet(tcSet(frame, 0, a0), 1, a1), ix)`. Argument
-- expressions only read locals, never the frame, so storing while later
-- arguments are still unevaluated cannot alias.
tcFillFrame : NamedCExp -> (index : Int) -> List NamedCExp -> NamedCExp
tcFillFrame frame ix values =
  let withArgs = foldl store frame (zip [0 .. cast (length values)] values)
  in tcHelperApp "tcSetFn" [withArgs, tcIntLit ix]
  where store : NamedCExp -> (Int, NamedCExp) -> NamedCExp
        store acc (slot, value) = tcHelperApp "tcSet" [acc, tcIntLit slot, value]

export
appendToName : String -> Name -> Name
appendToName suffix n =
  let (ns, name) = splitNS n
  in NS ns (UN $ Basic (show name ++ suffix))

-- The number of mutual tail calls a group makes as plain method calls
-- before it unwinds and starts again. Every non-tail call into a group
-- starts counting from zero, so nested recursion can hold this many extra
-- stack frames per level.
tcDirectCallLimit : Int
tcDirectCallLimit = 32

tcDepthArgName : Name
tcDepthArgName = MN "$tcDepth" 0

-- Names carry the group and member indexes because distinct names can
-- print alike (with blocks and case blocks of one function do).
tcDirectLabel : String
tcDirectLabel = "$tcd"

tcDirectName : (group : Int) -> (index : Int) -> Name -> Name
tcDirectName group index = appendToName (tcDirectLabel ++ show group ++ "$" ++ show index)

||| Whether a function is the direct variant of a member of a tail-call group
export
isTcDirectName : Name -> Bool
isTcDirectName (NS _ name) = isTcDirectName name
isTcDirectName (UN (Basic name)) = isInfixOf tcDirectLabel name
isTcDirectName _ = False

maxCasesInTcFunction : Nat
maxCasesInTcFunction = 10

splitTcFun : Int -> List NamedConstAlt -> List Function
splitTcFun groupIndex branches = go [] 0 branches where

  getSplitTcFunName : Int -> Name
  getSplitTcFunName 0 = tcFunction groupIndex
  getSplitTcFunName index = MN ("$tcOpt$" ++ show groupIndex) index

  createFunction : Int -> Bool -> List NamedConstAlt -> Function
  createFunction index hasNext branches =
    let tcArg = NmLocal emptyFC tcArgName
        defaultBranch =
          if hasNext then Just (NmApp emptyFC (NmRef emptyFC $ getSplitTcFunName (index + 1)) [tcArg]) else Nothing
        switch = NmConstCase EmptyFC (tcHelperApp "tcGetFn" [tcArg]) branches defaultBranch
        splitTcFunName = getSplitTcFunName index
    in MkFunction splitTcFunName emptyFC [tcArgName] switch

  go : List Function -> Int -> List NamedConstAlt -> List Function
  go acc _ [] = acc
  go acc index branches =
    let (currentCases, nextCases) = splitAt maxCasesInTcFunction branches
    in go (createFunction index (isCons nextCases) currentCases :: acc) (index + 1) nextCases

-- Converts a group of mutually tail recursive functions to a list of
-- toplevel function declarations.
--
-- Bounded stack growth: chains of mutual tail calls are short in practice
-- (a self-hosting typecheck averages 2.5 calls per entry into a group and
-- 99% of entries stay under 32), so the members call each other as plain
-- methods, with typed arguments that the JIT can inline. Each member has a
-- direct variant with a trailing parameter that counts the calls made so
-- far. A variant entered at `tcDirectCallLimit` does not run: it stores its
-- arguments and its index in a frame (Runtime.TcFrame) and returns the
-- frame. All the calls are tail calls, so the frame reaches the entry
-- point as the result of the chain; the loop there sees a frame, not a
-- result, and calls the member it names again, counting from zero. The
-- stack therefore never holds more than the limit of these calls, however
-- long the chain runs, and every member has a single body.
convertTcGroup : (tailRecLoopName : Name) -> TcGroup -> List Function
convertTcGroup loop g@(MkTcGroup gindex fs) =
  let functions = sortBy (comparing index) $ values fs
   in (loopFunction :: splitTcFun gindex (map dispatchAlt functions))
        ++ map toDirectFun functions ++ map toFun functions

  where tcFunName : Name
        tcFunName = tcFunction gindex

        tcLoopName : Name
        tcLoopName = MN "$tcLoop" gindex

        local : Name -> NamedCExp
        local = NmLocal EmptyFC

        -- every function in the group shares the frame, so it is sized for
        -- the largest member
        maxArity : Int
        maxArity = foldl (\acc, f => max acc (cast (length f.args))) 0 (values fs)

        -- The loop at the entry point: `while (value is a frame) value =
        -- dispatch(value)`, as a `$idrisTailRec` self-loop (lowered to a jvm
        -- goto) around a direct call to this group's dispatcher. It is
        -- emitted per group so that the call is monomorphic.
        loopFunction : Function
        loopFunction =
          let value = local tcArgName
              dispatch = NmApp EmptyFC (NmRef EmptyFC tcFunName) [value]
              body = NmConstCase EmptyFC (tcHelperApp "tcIsFrame" [value])
                       [MkNConstAlt (I 0) value]
                       (Just (NmApp EmptyFC (NmRef EmptyFC idrisTailRecName) [dispatch]))
          in MkFunction tcLoopName emptyFC [tcArgName] body

        -- A branch of the dispatcher: reads the member's arguments out of
        -- the frame and calls its direct variant, counting from zero. The
        -- frame goes back to the pool once the arguments are read:
        -- `tcRelease` returns the zero that the call starts counting from.
        dispatchAlt : TcFunction -> NamedConstAlt
        dispatchAlt (MkTcFunction n ix args _ _) =
          let frame = local tcArgName
              slots = zipWith (\slot, _ => slot) [0 .. cast (length args)] args
              argName = MN "$tcArg"
              call = NmApp EmptyFC (NmRef EmptyFC (tcDirectName gindex ix n))
                       (map (local . argName) slots ++ [tcHelperApp "tcRelease" [frame]])
              readArg = \slot, sc => NmLet EmptyFC (argName slot) (tcHelperApp "tcGet" [frame, tcIntLit slot]) sc
           in MkNConstAlt (I ix) (foldr readArg call slots)

        depth : NamedCExp
        depth = local tcDepthArgName

        -- Tail calls within the group become ordinary calls to the callee's
        -- direct variant, one level deeper. Everything else is unchanged:
        -- self tail calls are already `$idrisTailRec` loops and do not grow
        -- the stack.
        toDirect : NamedCExp -> NamedCExp
        toDirect (NmLet fc x y z) = NmLet fc x y $ toDirect z
        toDirect x@(NmApp fc (NmRef nfc n) xs) =
          if n == idrisTailRecName
             then x
             else case lookup n fs of
                    Just callee =>
                      let deeper = NmOp EmptyFC (Add IntType) [depth, tcIntLit 1]
                       in NmApp fc (NmRef nfc (tcDirectName gindex callee.index n)) (xs ++ [deeper])
                    Nothing => x
        toDirect (NmConCase fc sc a d) = NmConCase fc sc (map directCon a) (map toDirect d)
          where directCon : NamedConAlt -> NamedConAlt
                directCon (MkNConAlt x y tag xs z) = MkNConAlt x y tag xs (toDirect z)
        toDirect (NmConstCase fc sc a d) = NmConstCase fc sc (map directConst a) (map toDirect d)
          where directConst : NamedConstAlt -> NamedConstAlt
                directConst (MkNConstAlt x y) = MkNConstAlt x (toDirect y)
        toDirect x = x

        toDirectFun : TcFunction -> Function
        toDirectFun (MkTcFunction n ix args x fc) =
          let withinLimit = NmOp EmptyFC (LT IntType) [depth, tcIntLit tcDirectCallLimit]
              unwind      = tcFillFrame (tcHelperApp "tcNewFrame" [tcIntLit maxArity]) ix (map local args)
              body        = NmConstCase EmptyFC withinLimit [MkNConstAlt (I 1) (toDirect x)] (Just unwind)
           in MkFunction (tcDirectName gindex ix n) fc (args ++ [tcDepthArgName]) body

        toFun : TcFunction -> Function
        toFun (MkTcFunction n ix args x _) =
          let start = NmApp EmptyFC (NmRef EmptyFC (tcDirectName gindex ix n)) (map local args ++ [tcIntLit 0])
           in MkFunction n emptyFC args (NmApp EmptyFC (NmRef EmptyFC tcLoopName) [start])

-- Tail recursion optimizations: Converts all groups of
-- mutually tail recursive functions to an imperative loop.
tailRecOptim :  List TcGroup
             -> (tcOptimized : SortedSet Name)
             -> (tcLoopName : Name)
             -> List (Name, FC, List Name, NamedCExp)
             -> List Function
tailRecOptim groups names loop ts =
  let regular = mapMaybe toFun ts
      tailOpt = concatMap (convertTcGroup loop) groups
   in tailOpt ++ regular

  where toFun : (Name, FC, List Name, NamedCExp) -> Maybe Function
        toFun (n, fc, args, exp) =
          if contains n names
             then Nothing
             else Just $ MkFunction n fc args exp

||| Converts a list of toplevel definitions (potentially
||| several groups of mutually tail-recursive functions)
||| to a new set of tail-call optimized function definitions.
||| Only `MkNmFun`s are converted. Other constructors of `NamedDef`
||| are ignored and silently dropped.
export
functions :  (tcLoopName : Name)
          -> List (Name,FC,NamedDef)
          -> List Function
functions loop dfs =
  let ts     = mapMaybe def dfs
      groups = tailCallGroups ts
      names  = SortedSet.fromList $ concatMap (keys . functions) groups
   in tailRecOptim groups names loop ts
   where def : (Name,FC,NamedDef) -> Maybe (Name, FC, List Name, NamedCExp)
         def (n, fc, MkNmFun args x) = Just (n, fc, args, x)
         def _                    = Nothing
