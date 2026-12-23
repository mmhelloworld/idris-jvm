.. _general-install:

Install
=======

Requirements
------------

Java 21 or later. The ``idris2`` launcher runs the ``java`` that is first on ``PATH``.

Steps
-----

* Download the latest Idris 2 JVM release from `releases page <https://github.com/mmhelloworld/idris-jvm/releases/latest>`_. If you prefer Maven, Idris compiler is available in
  Maven central from `here <https://central.sonatype.com/artifact/io.github.mmhelloworld/idris-jvm-compiler>`_.
* Extract the archive and add ``idris2`` launcher script directory ``<EXTRACTED_DIRECTORY_ROOT>/exec`` to ``PATH``.
* Create an environment variable ``IDRIS2_PREFIX`` pointing to ``<EXTRACTED_DIRECTORY_ROOT>/env``

Then check that the compiler starts:

.. code-block:: console

  $ idris2 --version

Which download
--------------

A release has two archives:

* ``idris2-<version>.zip`` runs on Java 21 and later.
* ``idris2-<version>-java26.zip`` needs Java 26 or later. It is the same compiler built for Java 26, where pattern
  matching in the generated code is faster, so this one compiles faster.

Either compiler generates classes for the Java version that it runs on. See :ref:`general-building-projects` for
how to target an older one.

For editor support, see the :ref:`IntelliJ IDEA plugin <general-ide-support>`.
