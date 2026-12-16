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
