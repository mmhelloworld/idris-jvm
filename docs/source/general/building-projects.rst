.. _general-building-projects:

Building Projects
=================

A project of more than one file is described by a package file, as in any Idris 2 project. This page shows a
package built for the JVM and what is particular to this backend.

A package
---------

``area.ipkg``:

.. code-block:: text

  package shapes

  sourcedir = "src"
  modules = Shapes.Area
  main = Main
  executable = area

``src/Shapes/Area.idr``:

.. code-block:: idris

  module Shapes.Area

  public export
  data Shape = Circle Double | Rectangle Double Double

  export
  area : Shape -> Double
  area (Circle radius) = pi * radius * radius
  area (Rectangle width height) = width * height

``src/Main.idr``:

.. code-block:: idris

  module Main

  import Shapes.Area
  import System

  main : IO ()
  main = do
    args <- getArgs
    printLn (area (Rectangle 3 4))
    printLn args

Build and run
-------------

.. code-block:: console

  $ idris2 --build area.ipkg
  1/2: Building Shapes.Area (src/Shapes/Area.idr)
  2/2: Building Main (src/Main.idr)
  Now compiling the executable: area
  $ ./build/exec/area one two
  12.0
  ["area", "one", "two"]

The other package commands work as in Idris 2: ``--typecheck`` checks without generating code, ``--install``
installs the modules as a library for other packages to name in ``depends``, and ``--clean`` removes the build
output.

What is generated
-----------------

* ``build/ttc`` has the checked modules.
* ``build/exec/area`` is a launcher script, and ``build/exec/area.bat`` is the one for Windows.
* ``build/exec/area_app`` has the classes, also packed into ``area-classes.jar`` together with the classes of the
  Idris runtime that they need. The main class is ``<executable>.JvmMain``.

So the program also runs without the launcher:

.. code-block:: console

  $ java -cp "build/exec/area_app/*" area.JvmMain one two

Typechecking in parallel
------------------------

``--jobs <n>``, or ``-j <n>``, typechecks up to ``n`` modules at the same time. The modules that a module imports
are always finished first, so the output and the TTC files are the same as those of a serial build.

.. code-block:: console

  $ idris2 --jobs 4 --build area.ipkg

The environment variable ``IDRIS2_BUILD_JOBS`` does the same, and the option takes priority. This is experimental,
so the default is one. The gain depends on how wide the imports of the project are: more than four workers rarely
helps. Code generation is not parallel.

Java libraries
--------------

``jvmimports`` and ``jvmclasspath`` in the package file generate bindings for Java classes: see
:ref:`ffi-generating-bindings`. The jars have to be on the classpath when the program runs as well, which the
launcher takes from ``IDRIS2_JVM_CLASSPATH``:

.. code-block:: console

  $ IDRIS2_JVM_CLASSPATH=lib/commons-lang3-3.8.1.jar ./build/exec/area

JVM options
-----------

The launcher passes the options in ``JAVA_OPTS`` to ``java``, for system properties or the choice of garbage collector
for example. It sets the stack size and the heap size itself after those options, so ``-Xss``, ``-Xms`` and ``-Xmx``
in ``JAVA_OPTS`` have no effect. To change them, run ``java`` directly:

.. code-block:: console

  $ java -Xss16m -Xmx1g -cp "build/exec/area_app/*" area.JvmMain

Java version of the classes
---------------------------

The classes are for the Java version that the compiler runs on. To build on a newer Java for an older one, set
``IDRIS_JVM_TARGET_VERSION``:

.. code-block:: console

  $ IDRIS_JVM_TARGET_VERSION=21 idris2 --build area.ipkg

The Idris runtime that is packed with the program needs Java 21, so that is the oldest version a program runs on.
