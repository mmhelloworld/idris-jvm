.. _ffi-generating-bindings:

####################################
Generating bindings for Java classes
####################################

The ``%foreign`` declarations described in :ref:`ffi-calling-java-from-idris` don't have to be written by hand. The
compiler can read Java classes from the JDK or from the jars of a project and generate Idris modules with typed
bindings for them. A project names the classes it wants in its package file and imports the generated modules like
any other module.

A first example
===============

The package file lists the classes with their JVM names, that is with ``/`` between the parts of the package:

.. code-block:: text

  package inventory

  sourcedir = "src"
  main = Main
  executable = inventory

  jvmimports = "java/util/ArrayList, java/util/HashMap"

``src/Main.idr`` imports ``Java.Util``, the module that is generated for the Java package ``java.util``:

.. code-block:: idris

  module Main

  import Java.Util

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

``--build``, ``--install`` and ``--typecheck`` generate the bindings before they compile the package, so there is no
other command to run. The REPL and IDE mode generate them as well when they find the package file (``--find-ipkg``),
so that the imports resolve while editing.

What is generated
=================

Generated sources are written to ``build/jvm-ffi/src`` and compiled to ``build/jvm-ffi/ttc``. Nothing is written to
the source directory of the project, and a file is only written again when its contents change, so a build that
changes nothing doesn't compile the bindings again.

* **One module for each Java package.** The parts of the package name are capitalized: ``java/util`` is ``Java.Util``
  and ``org/apache/commons/lang3`` is ``Org.Apache.Commons.Lang3``.
* **One type and one namespace for each class**, both with the name of the class. The type is used in signatures and
  the namespace has the members: ``ArrayList String`` and ``ArrayList.add``. A nested class has the name of its outer
  class in front, as in ``Map_Entry``. A class whose name is a reserved word in Idris gets an underscore at the end,
  so ``org.objectweb.asm.Type`` is ``Type_``.
* **Constructors are called** ``new``, with the number of parameters added when there are any: ``ArrayList.new`` and
  ``ArrayList.new1 32``.
* **Type parameters of Java generics are Idris type parameters**, so ``ArrayList.get`` on an ``ArrayList String``
  returns a ``String`` without a cast.
* **Members run in any** ``HasIO`` **monad.**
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

Classes that are not in the JDK
===============================

JDK classes are always found. For other classes the compiler has to be told where they are, with ``jvmclasspath`` in
the package file:

.. code-block:: text

  jvmimports   = "org/apache/commons/lang3/StringUtils"
  jvmclasspath = "lib/commons-lang3-3.8.1.jar"

or with ``--jvm-classpath`` on the command line, which is how a build tool passes the dependencies that it resolved.
The command line takes precedence over the package file. The Idris Maven plugin passes the compile classpath of the
project this way, so with Maven the package file only needs ``jvmimports``.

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

For a program that is compiled from a single file, ``--jvm-ffi-import`` names the classes:

.. code-block:: console

  $ idris2 --jvm-ffi-import java/util/ArrayList,java/util/HashMap -o inventory Main.idr

In a package build, classes given this way are added to those of ``jvmimports``.

Limitations
===========

* The generator finds the members to generate by looking for their names in the sources. Refer to a member by its
  name in the source, qualified or not, as in the examples here. A member that is only reached through a re-export
  under another name is not generated, and the build then fails with an undefined name.
* Wildcards in generic types are replaced by their bound.
* A library that is installed does not install its generated bindings with it yet. Projects that use the library
  have to list the same classes in their own ``jvmimports``.
