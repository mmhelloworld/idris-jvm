||| Threads for building modules in parallel.
module Idris.ModTree.Worker

%default total

||| A thread for long-running work. Unlike with `fork`, an uncaught runtime
||| error ends the program instead of leaving others waiting for the thread.
export
data Worker : Type where [external]

%foreign "jvm:start(java/util/function/Function#apply#java/lang/Object#java/lang/Object io/github/mmhelloworld/idrisjvm/runtime/WorkerThread),io/github/mmhelloworld/idrisjvm/runtime/WorkerThread"
prim__startWorker : PrimIO () -> PrimIO Worker

%foreign "jvm:await(io/github/mmhelloworld/idrisjvm/runtime/WorkerThread void),io/github/mmhelloworld/idrisjvm/runtime/WorkerThread"
prim__awaitWorker : Worker -> PrimIO ()

export
startWorker : IO () -> IO Worker
startWorker action = fromPrim $ prim__startWorker (toPrim action)

export
awaitWorker : Worker -> IO ()
awaitWorker worker = fromPrim $ prim__awaitWorker worker

||| Puts the console output of modules built in parallel in the build order.
export
data OrderedOutput : Type where [external]

%foreign "jvm:create(io/github/mmhelloworld/idrisjvm/runtime/OrderedOutput),io/github/mmhelloworld/idrisjvm/runtime/OrderedOutput"
prim__orderedOutput : PrimIO OrderedOutput

%foreign "jvm:begin(io/github/mmhelloworld/idrisjvm/runtime/OrderedOutput int void),io/github/mmhelloworld/idrisjvm/runtime/OrderedOutput"
prim__beginOutput : OrderedOutput -> Int -> PrimIO ()

%foreign "jvm:end(int void),io/github/mmhelloworld/idrisjvm/runtime/OrderedOutput"
prim__endOutput : Int -> PrimIO ()

export
orderedOutput : IO OrderedOutput
orderedOutput = fromPrim prim__orderedOutput

||| Run an action as the given position in the order, counted from 1. Output is
||| shown once everything before it has finished. If the action failed, output
||| of everything after it is dropped.
export
withOutputOf : OrderedOutput -> Nat -> (failed : a -> Bool) -> IO a -> IO a
withOutputOf output num failed action
    = do fromPrim $ prim__beginOutput output (cast num)
         result <- action
         fromPrim $ prim__endOutput (if failed result then 1 else 0)
         pure result
