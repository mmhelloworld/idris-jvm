package io.github.mmhelloworld.idrisjvm.runtime;

import java.util.ArrayDeque;
import java.util.function.Function;

/**
 * A thread for long-running, CPU-bound Idris code, such as a worker of a parallel build. Compared to
 * {@link Runtime#fork(Function)}, it has its own trampoline frame pool that is reached without a
 * {@link ThreadLocal} lookup, and an uncaught error ends the program, as it does on the main thread,
 * instead of leaving other threads waiting for a worker that died.
 *
 * <p>The thread gets the JVM's default stack size, so {@code -Xss} applies to it.
 */
public final class WorkerThread extends Thread {
    private final ArrayDeque<Runtime.TcFrame> framePool = new ArrayDeque<>();

    private WorkerThread(Runnable action) {
        super(action, "idris-worker");
        setUncaughtExceptionHandler((thread, error) -> {
            error.printStackTrace();
            System.exit(1);
        });
    }

    public static WorkerThread start(Function<Object, Object> action) {
        var thread = new WorkerThread(() -> action.apply(0));
        thread.start();
        return thread;
    }

    public static void await(WorkerThread thread) throws InterruptedException {
        thread.join();
    }

    /** Trampoline frames for reuse; only this thread may access them. */
    ArrayDeque<Runtime.TcFrame> getFramePool() {
        return framePool;
    }
}
