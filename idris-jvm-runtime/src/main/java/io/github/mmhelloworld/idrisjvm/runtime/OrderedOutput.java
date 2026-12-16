package io.github.mmhelloworld.idrisjvm.runtime;

import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;
import java.util.function.Consumer;

/**
 * Puts the console output of tasks that run in parallel in a fixed order. Tasks are numbered from 1. The
 * output of the first unfinished task is written immediately; output of later tasks is kept until it is
 * their turn. When a task fails, output of the tasks after it is dropped, as if they had never started.
 *
 * <p>Instances are thread-safe.
 */
public final class OrderedOutput {
    private static final ThreadLocal<Task> CURRENT_TASK = new ThreadLocal<>();

    private final Consumer<String> output;
    private final Map<Integer, StringBuilder> pending = new HashMap<>();
    private final Set<Integer> finished = new HashSet<>();
    private final Set<Integer> failed = new HashSet<>();
    private int turn = 1;
    private boolean closed;

    OrderedOutput(Consumer<String> output) {
        this.output = output;
    }

    public static OrderedOutput create() {
        return new OrderedOutput(Runtime.STDOUT::writeLine);
    }

    /** Directs console output of the current thread to the given task until {@link #end}. */
    public static void begin(OrderedOutput orderedOutput, int number) {
        CURRENT_TASK.set(new Task(orderedOutput, number));
    }

    /** Finishes the current thread's task; {@code failed} is 1 if it failed and 0 otherwise. */
    public static void end(int failed) {
        var task = CURRENT_TASK.get();
        CURRENT_TASK.remove();
        task.orderedOutput.finish(task.number, failed != 0);
    }

    /** Writes to the current thread's task, or directly to {@code file} if there is none. */
    static void print(ChannelIo file, String string) {
        var task = CURRENT_TASK.get();
        if (task == null) {
            file.writeLine(string);
        } else {
            task.orderedOutput.write(task.number, string);
        }
    }

    synchronized void write(int number, String string) {
        if (closed) {
            return;
        }
        if (number == turn) {
            output.accept(string);
        } else {
            pending.computeIfAbsent(number, key -> new StringBuilder()).append(string);
        }
    }

    synchronized void finish(int number, boolean isFailed) {
        finished.add(number);
        if (isFailed) {
            failed.add(number);
        }
        while (!closed && finished.contains(turn)) {
            advance();
        }
    }

    private void advance() {
        closed = failed.contains(turn);
        turn++;
        var text = pending.remove(turn);
        if (!closed && text != null) {
            output.accept(text.toString());
        }
    }

    private record Task(OrderedOutput orderedOutput, int number) {
    }
}
