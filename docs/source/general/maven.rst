.. _general-maven:

Building with Maven
===================

The `Idris Maven plugin <https://github.com/mmhelloworld/idris-maven-plugin>`_ builds an Idris package as part of a
Maven build, so that the Idris classes end up in the jar of the project next to its Java classes. It needs no
installed compiler: it takes the compiler from Maven Central in the version of the ``idris-jvm-runtime`` dependency
of the project.

.. code-block:: xml
  :emphasize-lines: 2

  <properties>
    <idris.version>LATEST_VERSION</idris.version>
  </properties>

  <dependencies>
    <dependency>
      <groupId>io.github.mmhelloworld</groupId>
      <artifactId>idris-jvm-runtime</artifactId>
      <version>${idris.version}</version>
    </dependency>
  </dependencies>

  <build>
    <plugins>
      <plugin>
        <groupId>io.github.mmhelloworld</groupId>
        <artifactId>idris-maven-plugin</artifactId>
        <version>0.1.0</version>
        <executions>
          <execution>
            <goals>
              <goal>compile</goal>
            </goals>
          </execution>
        </executions>
      </plugin>
    </plugins>
  </build>

Replace ``LATEST_VERSION`` in the highlighted line with the latest release of Idris JVM:

.. image:: https://img.shields.io/maven-central/v/io.github.mmhelloworld/idris-jvm-runtime?label=latest%20version
  :target: https://central.sonatype.com/artifact/io.github.mmhelloworld/idris-jvm-runtime
  :alt: The latest version of idris-jvm-runtime on Maven Central

With a package file in the project root:

.. code-block:: console

  $ mvn package      # compiles the Idris package and puts its classes in the jar
  $ mvn idris:run    # runs the program on the runtime classpath of the project

The plugin runs ``idris2 --build`` on the package file and copies the classes to ``target/classes``. Its
`README <https://github.com/mmhelloworld/idris-maven-plugin#readme>`_ has the goals, the configuration and how
Idris libraries are published and used as Maven artifacts.

For Java classes of the project's dependencies in ``jvmimports`` (see :ref:`ffi-generating-bindings`), the plugin
passes the compile classpath of the project to the compiler, so the package file doesn't need ``jvmclasspath``. This
needs version 0.1.0 or later of the plugin.
