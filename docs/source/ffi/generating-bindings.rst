.. _ffi-generating-bindings:

####################################
Generating bindings for Java classes
####################################

The ``%foreign`` declarations described in :ref:`ffi-calling-java-from-idris` don't have to be written by hand. The
compiler can read Java classes from the JDK or from the jars of a project and generate Idris modules with typed
bindings for them. A program asks for a class by importing it, as a Java program does.

A first example
===============

``src/Main.idr`` imports the two classes it uses. The module name of a class is its Java name with every part of the
package capitalized, so ``java.util.ArrayList`` is ``Java.Util.ArrayList``:

.. code-block:: idris

  module Main

  import Java.Util.ArrayList
  import Java.Util.HashMap

  main : IO ()
  main = do
    fruits <- the (IO (ArrayList String)) ArrayList.new
    for_ ["pear", "apple", "fig"] $ \fruit => ArrayList.add fruits fruit
    ArrayList.Add2.add fruits 0 "kiwi"
    ArrayList.sort fruits (\a, b => if a < b then -1 else if a > b then 1 else 0)
    first <- ArrayList.get fruits 0
    putStrLn ("first: " ++ first)
    printLn !(ArrayList.size fruits)

    stock <- the (IO (HashMap String Int)) HashMap.new
    _ <- HashMap.put stock "apple" 3
    Just count <- HashMap.get stock "apple"
      | Nothing => putStrLn "apple: missing"
    putStrLn ("apple: " ++ show count)
    Nothing <- HashMap.get stock "durian"
      | Just _ => putStrLn "durian: unexpected"
    putStrLn "durian: not stocked"

.. code-block:: console

  $ idris2 --build inventory.ipkg
  1/1: Building Main (src/Main.idr)
  Now compiling the executable: inventory
  $ ./build/exec/inventory
  first: apple
  4
  apple: 3
  durian: not stocked

The package file needs nothing for this:

.. code-block:: text

  package inventory

  sourcedir = "src"
  main = Main
  executable = inventory

``--build``, ``--install`` and ``--typecheck`` generate the bindings before they compile the package, so there is no
other command to run. Compiling a single file generates them as well, and so do the REPL and IDE mode, also for an
import that is added to a file while the session is running.

Importing a class
=================

An import asks for bindings when it is not an Idris module and names a class that the compiler can find. An Idris
module with the same name always wins, so no existing import changes its meaning.

* The parts of the package are capitalized and the class keeps its name: ``org.apache.commons.lang3.StringUtils``
  is ``Org.Apache.Commons.Lang3.StringUtils``.
* A nested class is imported with the name of its outer class in front: ``java.util.Map.Entry`` is
  ``Java.Util.Map_Entry``, the name its type and namespace have.
* ``java.lang.String`` is the Idris ``String``. After ``import Java.Lang.String`` its methods take an Idris string:
  ``"foobar".substring 1 4``.
* A class whose name is reserved in Idris is imported by its own name, ``import Java.Lang.Integer``, and its type
  and namespace get an underscore at the end: ``Integer_.parseInt "42"``.
* Importing a class brings the bindings of its whole package module into scope, so the other classes that were
  imported from the same package anywhere in the project are visible too.

A name that is neither an Idris module nor a class is reported as a module that was not found. The error also names
the class that was looked for, because a missing dependency is then as likely as a misspelled name:

.. code-block:: text

  Error: Module Java.Util.ArayList not found
  Also not a class on the JVM classpath: java/util/ArayList

A method that is called with a dot on a value whose class is not imported is an undefined name. The error names the
imported classes, and the import that a string needs:

.. code-block:: text

  Error: While processing right hand side of main. Undefined name .substring.
  If this is a Java method, its class is not imported: none of the imported classes (Java.Util.ArrayList) has a method substring.
  The methods of a string need import Java.Lang.String.

Classes can also be listed in the package file, with their JVM names, that is with ``/`` between the parts of the
package. A source then imports the module of the Java package, ``import Java.Util``. This is the only way to name a
class whose package has a capital letter in it:

.. code-block:: text

  jvmimports = "java/util/ArrayList, java/util/HashMap"

What is generated
=================

Generated sources are written to ``build/jvm-ffi/src`` and compiled to ``build/jvm-ffi/ttc``. Nothing is written to
the source directory of the project, and a file is only written again when its contents change, so a build that
changes nothing doesn't compile the bindings again.

* **One module for each Java package.** The parts of the package name are capitalized: ``java/util`` is ``Java.Util``
  and ``org/apache/commons/lang3`` is ``Org.Apache.Commons.Lang3``.
* **One small module for each requested class**, ``Java.Util.ArrayList``, which only re-exports the module of its
  package.
* **One type and one namespace for each class**, both with the name of the class. The type is used in signatures and
  the namespace has the members: ``ArrayList String`` and ``ArrayList.add``. A nested class has the name of its outer
  class in front, as in ``Map_Entry``. A class whose name is a reserved word in Idris gets an underscore at the end,
  so ``org.objectweb.asm.Type`` is ``Type_`` and ``java.lang.Integer`` is ``Integer_``.
* **Constructors are called** ``new``, with the number of parameters added when there are any: ``ArrayList.new`` and
  ``ArrayList.new1 32``.
* **Type parameters of Java generics are Idris type parameters**, so ``ArrayList.get`` on an ``ArrayList String``
  returns a ``String`` without a cast.
* **Members run in any** ``HasIO`` **monad**, except the methods that are known to be pure, which are plain
  functions. See :ref:`jvm-ffi-pure-methods`.
* **Only the members that the sources of the project mention are generated.** This keeps the modules small and the
  build fast. The types of the classes and their ``Inherits`` instances are always generated.

Here is part of what was generated for the example above:

.. code-block:: idris

  namespace ArrayList
    %foreign "jvm:<init>(java/util/ArrayList),java/util/ArrayList"
    prim__new : PrimIO (Java.Util.ArrayList rt_0)
    export %inline
    new : (HasIO io) => io (Java.Util.ArrayList rt_0)
    new = primIO prim__new

    %foreign "jvm:.get(java/util/ArrayList int java/lang/Object),java/util/ArrayList"
    prim__get : Java.Util.ArrayList e -> Int -> PrimIO e
    export %inline
    get : (HasIO io) => Java.Util.ArrayList e -> Int -> io e
    get arg0 arg1 = primIO (prim__get arg0 arg1)

    %foreign "jvm:.sort(java/util/ArrayList java/util/Comparator void),java/util/ArrayList"
    prim__sort : Java.Util.ArrayList e -> Java.Util.Comparator e -> PrimIO ()
    export %inline
    sort : {e : Type} -> (HasIO io) => Java.Util.ArrayList e -> (e -> e -> Int) -> io ()
    sort {e} arg0 arg1 = primIO (prim__sort arg0 (jlambda arg1))

    namespace Add2
      %foreign "jvm:.add(java/util/ArrayList int java/lang/Object void),java/util/ArrayList"
      prim__Add2 : Java.Util.ArrayList e -> Int -> e -> PrimIO ()
      export %inline
      add : (HasIO io) => Java.Util.ArrayList e -> Int -> e -> io ()
      add arg0 arg1 arg2 = primIO (prim__Add2 arg0 arg1 arg2)

Overloaded methods
------------------
Java methods of one class can share a name. The first one that the class declares has the plain name in the namespace
of the class, and each of the others is in a namespace inside it that is named after the method and its number of
parameters: ``add(E)`` is ``ArrayList.add`` and ``add(int, E)`` is ``ArrayList.Add2.add``. All of them have the same
unqualified name, so ``add fruits "fig"`` and ``add fruits 0 "kiwi"`` both work where Idris can tell them apart by
their types. The qualified name is there for when it can't, for example for two overloads that differ only in
``int`` and ``long``.

Inherited methods
-----------------
The namespace of a class also has the public methods that the class inherits from its superclasses and interfaces,
and ``toString``, ``hashCode``, ``equals`` and ``getClass`` of ``Object``. ``ArrayList`` does not declare
``toString``, which it has from ``AbstractCollection``, but ``ArrayList.toString fruits`` works all the same. The
methods that a class declares itself come first, so an inherited method with the name of one of them is an overload
in a namespace of its own. Type parameters are those of the class that inherits the method: ``ArrayList.stream``
returns a ``Stream e``.

Calling a method with a dot
---------------------------
A method can be called on its receiver with a dot, like a field of a record:

.. code-block:: idris

    count <- fruits.size
    _ <- fruits.add "fig"
    putStrLn !(fruits.toString)

For each method that is called this way the generator also defines the function ``(.size)``, which is the name that
Idris looks for in ``fruits.size``. Which class is meant follows from the type of ``fruits``, so its type has to be
known at the call. Constructors and static methods have no receiver and are called by their qualified name.

Functions for functional interfaces
-----------------------------------
Where a Java method takes a functional interface such as ``Comparator`` or ``Function``, the binding takes an Idris
function and converts it. That is why ``ArrayList.sort`` above is called with a lambda.

Subtypes
--------
The generator declares an ``Inherits`` instance for every superclass and interface of a class, and a parameter of a
class or interface type accepts any value whose type inherits from it. A method that wants a ``Collection e`` can so
be given an ``ArrayList e``.

Methods that return null
------------------------
A method that may return ``null`` returns a ``Maybe``:

.. code-block:: idris

    %foreign "jvm:.get(java/util/HashMap java/lang/Object java/lang/Object),java/util/HashMap"
    prim__get : Java.Util.HashMap k v -> Java.Lang.Object -> PrimIO v
    export %inline
    get : (HasIO io, Inherits a1 Java.Lang.Object) => Java.Util.HashMap k v -> a1 -> io (Maybe v)
    get arg0 arg1 = nullableToMaybe <$> primIO (prim__get arg0 (the Java.Lang.Object (subtyping arg1)))

The generator knows this from a ``@Nullable`` or ``@CheckForNull`` annotation on the method, and for the JDK, which
has no such annotations, from a list of methods that is built into the compiler: the lookups and removals of
``Map``, and ``poll`` and ``peek`` of queues and deques among others. Any other method that returns ``null`` gives
a ``null`` to the Idris program.

.. _jvm-ffi-pure-methods:

Pure methods
------------
A method that only computes a value from values that cannot change is a plain function. It needs no ``IO``:

.. code-block:: idris

  import Java.Lang.String
  import Java.Lang.Math

  middle : String -> String
  middle s = s.substring 1 4

  hypotenuse : Double -> Double -> Double
  hypotenuse a b = Math.sqrt (a * a + b * b)

.. code-block:: idris

    %foreign "jvm:.substring(java/lang/String int int java/lang/String),java/lang/String"
    prim__substring1 : String -> Int -> Int -> String
    export %inline
    substring : String -> Int -> Int -> String
    substring arg0 arg1 arg2 = (prim__substring1 arg0 arg1 arg2)

A method is pure when it is marked as free of side effects and, in addition, the receiver, every parameter and the
result are immutable. The second condition is needed because the annotations that Java libraries use only say that
a method changes nothing: ``List.size`` is ``@Pure`` for the Checker Framework, but its answer changes when the
list does, so in Idris it has to stay an action.

A method is marked as free of side effects by

* an annotation named ``@Pure`` or ``@SideEffectFree`` (Checker Framework), or ``@Contract(pure = true)``
  (JetBrains), from any package;
* its class being immutable, for an instance method: the class is annotated ``@Immutable`` (Error Prone, JCIP) or
  is one of the JDK classes annotated ``@ValueBased``, such as those of ``java.time``;
* a list that is built into the compiler, as the JDK has no purity annotations: the methods, static methods and
  constructors of ``String``, the boxed primitives, ``BigInteger`` and ``BigDecimal``, and the static methods of
  ``Math`` and ``StrictMath``. ``Integer.getInteger``, ``Long.getLong``, ``Boolean.getBoolean`` and
  ``Math.random`` are left out, as they read a system property or the random number generator.

The immutable types are the primitives, ``String``, the boxed primitives, ``BigInteger``, ``BigDecimal``, and
for the methods of a class that is annotated as immutable, that class. Anything else keeps a method an action:
``word.contains "oo"`` is one, because the parameter is a ``CharSequence``, which may be a ``StringBuilder``.
So does a ``void`` result.

To bind other methods as functions, name them in the package file or on the command line, each with the JVM name
of its class. Every overload of the name is then pure, whatever its types; the compiler does not check the claim.

.. code-block:: text

  jvmpure = "java/lang/String.contains, java/util/Optional.isPresent"

.. code-block:: console

  $ idris2 --jvm-ffi-pure java/lang/String.contains -o inventory Main.idr

A pure method still throws the exceptions it throws in Java: ``"abc".substring 5`` ends the program with a
``StringIndexOutOfBoundsException``.

Classes that are not in the JDK
===============================

JDK classes are always found. For other classes the compiler has to be told where they are, with ``jvmclasspath`` in
the package file:

.. code-block:: text

  jvmclasspath = "lib/commons-lang3-3.8.1.jar"

or with ``--jvm-classpath`` on the command line, which is how a build tool passes the dependencies that it resolved.
The command line takes precedence over the package file. The Idris Maven plugin passes the compile classpath of the
project this way, so with Maven the package file needs neither.

The program needs the same classes when it runs. The launcher that the compiler generates adds the classpath in the
environment variable ``IDRIS2_JVM_CLASSPATH``:

.. code-block:: console

  $ IDRIS2_JVM_CLASSPATH=lib/commons-lang3-3.8.1.jar ./build/exec/main

Finding the members of a class
==============================

``--jvm-ffi-list`` prints the Idris signatures of everything that can be generated for a class, without generating
anything:

.. code-block:: console

  $ idris2 --jvm-ffi-list java/util/ArrayList
  -- java/util/ArrayList  (import Java.Util)
  namespace ArrayList
    new1 : (HasIO io) => Int -> io (Java.Util.ArrayList rt_0)
    new : (HasIO io) => io (Java.Util.ArrayList rt_0)
    trimToSize : (HasIO io) => Java.Util.ArrayList e -> io ()
    ensureCapacity : (HasIO io) => Java.Util.ArrayList e -> Int -> io ()
    size : (HasIO io) => Java.Util.ArrayList e -> io Int
    ...

Add ``--jvm-classpath`` for classes that are not in the JDK.

Without a package file
======================

A program that is compiled from a single file imports its classes in the same way:

.. code-block:: console

  $ idris2 -o inventory Main.idr

``--jvm-ffi-import`` names more classes on the command line, with their JVM names. In a package build, classes given
this way are added to those of ``jvmimports``.

.. code-block:: console

  $ idris2 --jvm-ffi-import java/util/ArrayList,java/util/HashMap -o inventory Main.idr

Limitations
===========

* The generator finds the members to generate by looking for their names in the sources. Refer to a member by its
  name in the source, qualified or not, as in the examples here. A member that is only reached through a re-export
  under another name is not generated, and the build then fails with an undefined name.
* Wildcards in generic types are replaced by their bound.
* A receiver must have the type of the class whose method is called. To call a method of ``Collection`` on an
  ``ArrayList``, use the method that ``ArrayList`` inherits (``ArrayList.stream``, or ``fruits.stream``), or
  convert the value with ``subtyping``.
* A call with a dot is ambiguous for two overloads that differ only in ``int`` and ``long``, as an unqualified
  call is. Use the qualified name there.
* A pure method is a plain function, so its name can clash with an Idris function where an action did not.
  ``String.length "abc"`` is ambiguous between the Java method and ``Prelude.String.length``; write
  ``"abc".length``, or the full name ``Java.Lang.String.length``. For the same reason two overloads of a pure
  method that differ in the number of arguments need a known result type: ``parseInt "42" + 1`` needs a type
  signature or ``the Int``.
* A library that is installed does not install its generated bindings with it yet. Projects that use the library
  have to import the same classes themselves.
* In a session that is running, bindings are generated again when a file is loaded that imports a new class or
  refers to a member that was not referred to before. Members that other files refer to are picked up by the next
  build or the next start of the session.
