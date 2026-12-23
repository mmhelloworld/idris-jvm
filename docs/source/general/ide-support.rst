.. _general-ide-support:

IntelliJ IDEA Plugin
====================

The `Idris 2 (JVM) plugin for IntelliJ IDEA <https://plugins.jetbrains.com/plugin/32261-idris-2-jvm>`_ provides editor
support backed by this compiler. It talks to the compiler's IDE mode, so what the editor shows is what the compiler
knows: types, documentation, holes and errors come from the same session that would build the project. The source is
at `mmhelloworld/idris-intellij <https://github.com/mmhelloworld/idris-intellij>`_.

Setup
-----

1. Install the compiler as described in :ref:`general-install`. The plugin needs Idris JVM 0.8.3 or later, and 0.8.7
   or later for the Java FFI features.
2. Install the plugin from the link above, or from within the IDE via *Settings → Plugins → Marketplace* by searching
   for "Idris 2 JVM". It supports IntelliJ IDEA 2024.2 and later.
3. Set the ``idris2`` executable under *Settings → Languages & Frameworks → Idris 2*: ``<idris-jvm>/exec/idris2`` of a
   release, or ``<idris-jvm>/build/exec/idris2`` of a source build. The launcher honors ``JAVA_OPTS``.
4. Open a project that has ``.idr`` files. The plugin starts one ``idris2 --ide-mode`` process for each directory
   with a package file, or for the content root if there is none, and loads files as they are opened and saved.

Highlighting and diagnostics
----------------------------

Files are highlighted lexically at once, and after each successful load with the compiler's own semantic
highlighting, which tells types, functions, data constructors and bound variables apart. Literate Idris (``.lidr``
with bird tracks) is supported too.

Compiler errors and warnings are shown at their exact spans and refreshed when the file is saved, with the compiler's
"did you mean" hints on hover. Build progress is in the status bar.

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/diagnostics.gif
   :alt: Compiler diagnostics
   :width: 100%

Quick documentation
-------------------

Quick documentation on a name shows its doc comment with its type signature, totality and visibility. It is resolved
to the exact symbol under the caret, not to every definition with that name.

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/quick-doc.png
   :alt: Quick documentation
   :width: 100%

Navigation
----------

Go to definition works across modules:

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/goto-def.gif
   :alt: Go to definition
   :width: 100%

The *Structure* tool window lists the declarations of a file, and selecting one moves the editor to it. The *File
Structure* popup (``⌘F12``) does the same with filtering by typing:

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/structure-nav.gif
   :alt: Structure view and File Structure popup
   :width: 100%

Declarations can be folded, the breadcrumbs show the path to the caret through nested definitions (a function and
its ``where`` block, for example), and *Highlight Usages* (``⌘F7``) marks every occurrence of the name under the
caret in the file:

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/folding-breadcrumbs-usages.gif
   :alt: Code folding, breadcrumbs and highlight usages
   :width: 100%

Code completion
---------------

Completion asks the compiler for the names that are in scope:

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/completion.gif
   :alt: Code completion
   :width: 100%

Java FFI completion and auto-import
-----------------------------------

On a Java class from :ref:`generated bindings <ffi-generating-bindings>`, completion offers every member of the
class that can be called, with its Idris signature, including members that have no binding yet. Those are marked
``java (import)``. Accepting one adds the class to ``jvmimports`` in the package file if it is not there and
generates the bindings in the background under ``build/jvm-ffi``, just as a build would, so that the new reference
resolves.

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/ffi-completion.gif
   :alt: Java FFI member completion and auto-import
   :width: 100%

Interactive editing
-------------------

The type-driven editing commands of Idris are intentions on ``Alt-Enter``:

* case split on a pattern variable
* add clause
* proof search, with the next solution on request
* generate definition, also with further solutions
* make lemma, make case and make with
* introduce constructor
* refine a hole with an expression

Case split:

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/case-split.gif
   :alt: Case split
   :width: 100%

Proof search filling a hole:

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/proof-search.gif
   :alt: Proof search
   :width: 100%

Holes
-----

The *Holes* tool window lists each hole of the loaded file with its type and context, and is refreshed on every
load. Double-clicking a hole moves the editor to it.

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/holes.gif
   :alt: Holes tool window
   :width: 100%

REPL
----

The *Idris REPL* tool window is a REPL on the same compiler session as the editor, so it sees the file that is
loaded:

.. image:: https://raw.githubusercontent.com/mmhelloworld/idris-intellij/main/docs/images/repl.gif
   :alt: Idris REPL
   :width: 100%

Run and debug
-------------

An *Idris* run configuration (*Run → Edit Configurations → + → Idris*) builds a package that has ``main`` and
``executable`` and starts the program on the JVM. The package file can be left empty if the project root has exactly
one.

*Debug* uses IntelliJ's Java debugger and so needs IntelliJ IDEA with the bundled Java plugin:

* line breakpoints in ``.idr`` and ``.lidr`` files, on clause lines, ``let`` bindings, case alternatives and
  statements of ``do`` blocks
* step over, into and out by statement
* stack frames named after Idris functions, with the frames of the runtime hidden
* variables with their source names, data values shown by constructor with their fields, and lazy values shown as
  thunks without forcing them
* evaluation of Idris expressions in watches, *Evaluate Expression*, on hover, and in breakpoint conditions and log
  expressions. Simple arithmetic and comparisons are evaluated at once. Anything else, such as a call to a function
  of the project, is compiled by the project's compiler and run in the program that is being debugged, so an
  expression with effects really performs them.

The `debugging guide <https://github.com/mmhelloworld/idris-intellij/blob/main/docs/DEBUGGING.md>`_ of the plugin has
the details and the current limitations.

Limitations
-----------

IDE mode has no rename and no search for references by position, so the plugin doesn't offer *Rename* or *Find
Usages* across files.
