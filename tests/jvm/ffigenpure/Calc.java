package com.example;

import java.util.List;

// Purity markers as libraries spell them. Only the simple names matter to the generator, so the
// test declares its own rather than depend on the Checker Framework or JetBrains annotations.
public final class Calc {
    public @interface Pure { }

    public @interface Contract {
        boolean pure() default false;
    }

    public @interface Immutable { }

    private static int calls = 0;

    private Calc() {
    }

    @Pure
    public static int twice(int n) {
        return n * 2;
    }

    @Contract(pure = true)
    public static String label(String name, int n) {
        return name + "#" + n;
    }

    // Annotated, but its answer depends on a list that can change: stays an action.
    @Pure
    public static int sizeOf(List<String> items) {
        return items.size();
    }

    // Not annotated: an action.
    public static int nextCall() {
        return ++calls;
    }

    // Not annotated and without arguments; the test names it with --jvm-ffi-pure.
    public static String version() {
        return "1.0";
    }

    @Immutable
    public static final class Point {
        private final int x;
        private final int y;

        public Point(int x, int y) {
            this.x = x;
            this.y = y;
        }

        public static Point of(int x, int y) {
            return new Point(x, y);
        }

        public int x() {
            return x;
        }

        public Point plus(Point other) {
            return new Point(x + other.x, y + other.y);
        }

        @Override
        public String toString() {
            return "(" + x + ", " + y + ")";
        }
    }
}
