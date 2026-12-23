.. _general-troubleshooting:

Troubleshooting
===============

``NoClassDefFoundError`` for ``M_<name>/M_Main`` when the program starts
------------------------------------------------------------------------

The program was built on a file system that ignores case, as those of macOS and Windows do by default, and the name
of the executable differs from the first part of one of its module names only in case: an executable ``shapes``
with a module ``Shapes.Area``, for example. The classes of the two end up in one directory. Give the executable
another name.

``Corrupt TTC data`` or a TTC version error during a build
----------------------------------------------------------

The files in ``build/ttc`` were written by another build of the compiler. Remove the ``build`` directory, or run
``idris2 --clean`` on the package, and build again.

``Unknown flag --jobs``
-----------------------

The option is new in 0.8.8. ``idris2 --version`` shows which compiler is first on ``PATH``.

``ClassNotFoundException`` for a Java class that was imported with ``jvmimports``
---------------------------------------------------------------------------------

The classpath that the bindings were generated from is not passed on to the program. Put the same jars in
``IDRIS2_JVM_CLASSPATH`` when running it. See :ref:`ffi-generating-bindings`.

An import of a generated module such as ``Java.Util`` is not found
------------------------------------------------------------------

The class has to be named in ``jvmimports`` of the package file, and the command has to see the package file:
``--build``, ``--typecheck`` and ``--install`` take it as their argument, and the REPL and IDE mode need
``--find-ipkg``. For a single file, name the classes with ``--jvm-ffi-import``.

``-Xmx`` or ``-Xss`` in ``JAVA_OPTS`` has no effect
---------------------------------------------------

The launchers set these themselves, after the options of ``JAVA_OPTS``. Run ``java`` directly to change them: see
:ref:`general-building-projects`.
