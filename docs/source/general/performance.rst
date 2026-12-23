.. _general-performance:

Performance
===========

What the backend does
---------------------

The JVM has no tail calls and boxes every value that is used as an ``Object``, so the backend works on both:

* **Unboxed values.** Functions take and return ``int``, ``long``, ``double`` and ``char`` directly. Enumeration
  types and ``Bool`` are ``int``. Constructor fields that are declared with a primitive type are stored and read
  unboxed.
* **Specialisation.** A polymorphic function or constructor that is used with primitive types gets a copy for those
  types, so that a ``List Int`` or a fold over ``Double`` doesn't box each element.
* **Tail calls.** Self tail calls are loops, pairs of mutually tail-recursive functions are fused into one loop, and
  larger groups call each other directly up to a depth of 32 before they continue on a trampoline. See
  :ref:`tail-call-optimization-overview`.
* **Integers.** ``Integer`` and ``Nat`` are a ``Long`` while the value fits in 64 bits and a ``BigInteger`` only
  beyond that.
* **Pattern matching on Java 26 or later** reads the constructor of a value from a field. Classes for earlier
  versions call a method instead, because their JIT compiler can read a wrong value from such a field
  (`JDK-8327963 <https://bugs.openjdk.org/browse/JDK-8327963>`_).

Compile times
-------------

The compiler is the largest Idris program at hand, so its own build is the benchmark: each compiler builds its own
sources, and the time is split into typechecking and code generation. The reference is the Chez-hosted Idris 2
compiler built from the upstream commit that this repository has merged.

On a GitHub Actions runner, on one thread, for 0.8.8:

.. list-table::
   :header-rows: 1

   * -
     - typecheck
     - codegen
     - total
     - relative to Chez
   * - Chez
     - 154.2s
     - 64.8s
     - 218.9s
     -
   * - JVM on Java 21
     - 156.6s
     - 44.7s
     - 201.3s
     - 0.92
   * - JVM on Java 26
     - 145.6s
     - 44.8s
     - 190.4s
     - 0.87

Read the ratios and not the seconds: the runners are shared machines, and other runs of the same comparison gave
0.87 for Java 21. The two compilers also don't build the same sources, since this repository has the JVM backend in
addition. Typechecking the upstream sources, the JVM compiler on Java 21 took 0.93 of Chez's time in that run.

With ``--jobs 4`` on an M-series laptop the JVM compiler built itself in 93s on Java 21 and in 83s with the build for
Java 26, where Chez took 163s.

The `Performance workflow <https://github.com/mmhelloworld/idris-jvm/actions/workflows/performance.yml>`_ runs this
comparison for changes to the compiler, and the page of each run has its table.
