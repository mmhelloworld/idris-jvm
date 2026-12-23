.. _tutorial-index:

########
Overview
########

* Idris JVM compiles Idris programs into JVM bytecode.
  The compiler is self hosting so the compiler itself is written in Idris and runs on the JVM. It needs Java 21 or
  later, and it builds itself about as fast as the Chez-hosted Idris 2 compiler does.

* The generated classes are for the Java version that the compiler runs on. On Java 26 or later that enables faster
  pattern matching, and releases have a second download, built for Java 26, that makes use of it. The environment
  variable ``IDRIS_JVM_TARGET_VERSION`` selects the class file version of an older Java instead, for example ``21``.

* Idris basic types are mapped to Java types. Idris modules and functions are compiled into Java classes and
  static methods respectively.

  +------------------------+---------------------+
  | Idris                  | JVM                 |
  +========================+=====================+
  | Int8, Int16, Int32,    |                     |
  | Int,                   | int                 |
  | Bits8, Bits16, Bits32, |                     |
  | Bool                   |                     |
  +------------------------+---------------------+
  | Int64, Bits64          | long                |
  +------------------------+---------------------+
  | Double                 | double              |
  +------------------------+---------------------+
  |                        | ``Long`` while the  |
  | Nat, Integer           | value fits in 64    |
  |                        | bits, BigInteger    |
  |                        | beyond that         |
  +------------------------+---------------------+
  | Enumeration types      |                     |
  | (constructors without  | int                 |
  | fields)                |                     |
  +------------------------+---------------------+
  | Other data types       | A class for each    |
  |                        | constructor         |
  +------------------------+---------------------+
  | Char                   | char                |
  +------------------------+---------------------+
  | String                 | String              |
  +------------------------+---------------------+
  | Module, Namespace      | Class               |
  +------------------------+---------------------+
  | Function               | Static methods      |
  +------------------------+---------------------+
  |                        | Java 8 lambda -     |
  |                        | ``invokedynamic``   |
  | Lambda                 | targeting           |
  |                        | ``Function``        |
  |                        | interface           |
  +------------------------+---------------------+
  | Nil arity function     | Memoized lambda     |
  +------------------------+---------------------+

* Values are kept unboxed where the types allow it. Functions take and return ``int``, ``long``, ``double`` and
  ``char`` directly, constructor fields that are declared with one of these types are stored as such, and functions
  and constructors that are polymorphic get specialised copies for the primitive types they are used with.

* **Tail recursion** is eliminated using JVM's ``GOTO`` (``while`` loop equivalent in Java). For the following code,
  ``sum 50000`` wouldn't overflow the stack. See :ref:`tail-call-optimization-self-tail-recursion` for more details.

.. code-block:: idris

    sum : Nat -> Nat
    sum n = go 0 n where
      go : Nat -> Nat -> Nat
      go acc Z = acc
      go acc n@(S k) = go (acc + n) k

* **Mutual tail calls** don't grow the stack either. Two functions that call each other in tail position are fused
  into one loop. In larger groups the functions call each other directly up to a fixed depth and continue on a
  trampoline beyond it. For the following code, ``isOdd 100000`` wouldn't overflow the stack.
  See :ref:`tail-call-optimization-mutual-tail-recursion` for more details.

.. code-block:: idris

    mutual
      isEven : Nat -> Bool
      isEven Z = True
      isEven (S k) = isOdd k

      isOdd : Nat -> Bool
      isOdd Z = False
      isOdd (S k) = isEven k

* **FFI - Calling Java from Idris:** From Idris, invoking Java static methods, instance methods,
  constructors are all supported. An example is shown below. See :ref:`ffi-calling-java-from-idris` for more details.

.. code-block:: idris

    %foreign "jvm:toBinaryString(int java/lang/String),java/lang/Integer"
    intToBinaryString : Int -> String

    main : IO ()
    main = printLn $ intToBinaryString 128

* **FFI - Generated bindings:** The ``%foreign`` declarations don't have to be written by hand. A package names the
  Java classes that it uses and the compiler generates typed bindings for them, with Java generics as type
  parameters, Idris functions for functional interfaces and ``Maybe`` for methods that can return ``null``.
  See :ref:`ffi-generating-bindings` for more details.

.. code-block:: text

    jvmimports = "java/util/ArrayList, java/util/HashMap"

.. code-block:: idris

    import Java.Util

    main : IO ()
    main = do
      fruits <- the (IO (ArrayList String)) ArrayList.new
      ignore $ ArrayList.add fruits "apple"
      printLn !(ArrayList.size fruits)

* **FFI - Calling Idris from Java**
  Idris functions can be exported to Java as static functions, instance functions and constructors. Java classes with
  fields can be created. Java annotations can be generated as well.
  See :ref:`ffi-calling-idris-from-java` for more details.

* **Parallel builds:** ``--jobs <n>`` typechecks up to ``n`` modules of a package at the same time, for example
  ``idris2 --jobs 4 --build package.ipkg``. The output is the same as that of a serial build. This is experimental and
  the default is one.

* **IDE support:** The IntelliJ IDEA plugin has highlighting, diagnostics, completion, navigation, the interactive
  editing commands, a REPL, and running and debugging of Idris programs on the JVM.
  See :ref:`general-ide-support` for more details.
