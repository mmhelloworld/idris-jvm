package io.github.mmhelloworld.idrisjvm.runtime;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;

class OrderedOutputTest {
    private final StringBuilder written = new StringBuilder();
    private final OrderedOutput output = new OrderedOutput(written::append);

    @Test
    void writesOutputOfFirstUnfinishedTaskImmediately() {
        output.write(1, "a");

        assertEquals("a", written.toString());
    }

    @Test
    void keepsOutputOfLaterTasksUntilTheirTurn() {
        output.write(3, "c");
        output.finish(3, false);
        output.write(2, "b");
        output.write(1, "a");
        assertEquals("a", written.toString());

        output.finish(1, false);
        assertEquals("ab", written.toString());

        output.write(2, "B");
        output.finish(2, false);
        assertEquals("abBc", written.toString());
    }

    @Test
    void dropsOutputAfterFirstFailure() {
        output.write(3, "c");
        output.finish(3, true);
        output.write(2, "b");
        output.finish(2, true);
        output.write(1, "a");
        output.finish(1, false);
        output.write(4, "d");

        assertEquals("ab", written.toString());
    }
}
