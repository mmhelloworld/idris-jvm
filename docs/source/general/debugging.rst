.. _general-debugging:

Debugging
=========

Idris programs that are compiled for the JVM can be debugged in IntelliJ IDEA with the
:ref:`plugin <general-ide-support>`, which uses the Java debugger of the IDE. The classes carry line numbers and the
names of local variables for this.

Starting a session
------------------

1. Give the package file an entry point with ``main`` and ``executable``.
2. Create an *Idris* run configuration under *Run → Edit Configurations*. The package file can be left empty if the
   project root has exactly one.
3. Set breakpoints by clicking in the gutter of ``.idr`` or ``.lidr`` files, and start *Debug*. The configuration
   builds the package first and then starts the program with the debugger attached.

What works
----------

* **Line breakpoints** on clause lines, ``let`` bindings, case alternatives and the statements of ``do`` blocks.
* **Stepping** over, into and out, statement by statement.
* **Stack frames** with the names of Idris functions, such as ``area:14, Shapes``. The frames of the runtime are
  hidden.
* **Variables** with their names from the source. Data values show their constructor and its fields, and lazy values
  show whether they were evaluated, without being forced.
* **Conditions and log expressions** on breakpoints.

Evaluating expressions
----------------------

Watches, *Evaluate Expression*, hovering and breakpoint conditions take Idris expressions over the variables of the
paused frame, such as ``radius > 10.0 && name /= "unit"``.

* Literals, variables, arithmetic, comparisons, ``&&``, ``||``, ``++`` and a few functions (``not``, ``abs``,
  ``min``, ``max``, ``div``, ``mod``) are evaluated at once by the plugin.
* Anything else, such as ``area shape > 10.0`` with a function of the project, is compiled by the compiler of the
  project and run inside the program that is being debugged. The first evaluation of an expression takes a few
  seconds for that, and later ones are a method call.

An expression that is compiled really runs in the program: if it prints or changes something, that happens. The
project has to be built for it, which the run configuration does.

How names map to classes
------------------------

This helps when reading a stack trace or attaching another tool:

* A module ``Data.Helper`` is the class ``M_Data.M_Helper``, and its data constructors are classes below it.
* A module with a single name, ``Foo``, is the class ``<executable>.Foo``.
* The entry point is ``<executable>.JvmMain``.

Limitations
-----------

* Code that the compiler inlined from another module has no line numbers, so stepping doesn't enter it.
* Record projections can't be used in expressions that the plugin evaluates itself.
* Values of constructor types can be watched but not compared in those expressions.

The `debugging guide <https://github.com/mmhelloworld/idris-intellij/blob/main/docs/DEBUGGING.md>`_ of the plugin has
more detail.
