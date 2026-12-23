package io.github.mmhelloworld.idrisjvm.assembler;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.Arrays;
import java.util.stream.Stream;

import static io.github.mmhelloworld.idrisjvm.runtime.IdrisSystem.getOsName;
import static java.lang.System.lineSeparator;
import static java.nio.charset.StandardCharsets.UTF_8;
import static java.nio.file.Files.setPosixFilePermissions;
import static java.util.stream.Collectors.joining;

/**
 * Writes the scripts that start a compiled program: a shell script and a batch file.
 *
 * <p>The scripts pass {@code JAVA_OPTS} after their own options, because the JVM takes the last
 * value of an option such as {@code -Xss}. Two kinds of options can't be given twice like that: the
 * JVM refuses a second garbage collector, and an initial heap size above the maximum heap size. So
 * the scripts leave out their own choice of each when {@code JAVA_OPTS} has one.
 */
final class Launcher {
  private static final String DEFAULT_GC_OPTION = "-XX:+UseParallelGC";
  // The terminal library calls native code, which newer Java versions warn about and are going to refuse
  // without this option
  private static final String NATIVE_ACCESS_OPTION = "--enable-native-access=ALL-UNNAMED";

  private Launcher() {
  }

  static void write(String directoryName, String fileName, String mainClass, String defaultOptions) throws IOException {
    var options = defaultOptions.trim().isEmpty() ? new String[0] : defaultOptions.trim().split("\\s+");
    var heapOptions = Arrays.stream(options).filter(Launcher::isHeapSize).collect(joining(" "));
    var otherOptions = Arrays.stream(options).filter(option -> !isHeapSize(option)).collect(joining(" "));
    writePosix(directoryName, fileName, mainClass, heapOptions, otherOptions);
    writeWindows(directoryName, fileName, mainClass, heapOptions, otherOptions);
  }

  private static boolean isHeapSize(String option) {
    return option.startsWith("-Xms") || option.startsWith("-Xmx");
  }

  private static void writeWindows(String directoryName, String fileName, String mainClass, String heapOptions,
                                   String otherOptions) throws IOException {
    var exe = new File(directoryName, fileName + ".bat");
    var batHeader = "@echo off";
    var setAppDir = "set \"APP_DIR=%~dp0" + fileName + "_app\"";
    // Build the classpath into a variable so IDRIS2_JVM_CLASSPATH (project dependency jars resolved by
    // Maven/Gradle/the IDE) can be appended only when set — avoiding a trailing ';' that would put the
    // CWD on the classpath. Quote the final -cp value so a %~dp0 install path with spaces survives.
    // Jars only: a directory entry would prevent CDS archive dumping.
    var setClasspath = "set \"IDRIS2_CLASSPATH=%APP_DIR%\\*\"";
    var appendClasspath =
      "if not \"%IDRIS2_JVM_CLASSPATH%\"==\"\" set \"IDRIS2_CLASSPATH=%IDRIS2_CLASSPATH%;%IDRIS2_JVM_CLASSPATH%\"";
    // CDS only applies when the classpath is exactly the app jars: an IDRIS2_JVM_CLASSPATH entry
    // pointing at a class directory would make every run fail the archive dump, noisily.
    var clearCdsOpts = "set \"CDS_OPTS=\"";
    var setCdsOpts = "if \"%IDRIS2_JVM_CLASSPATH%\"==\"\" set \"CDS_OPTS=-Xlog:cds*=off -XX:+AutoCreateSharedArchive"
      + " -XX:SharedArchiveFile=%APP_DIR%\\" + fileName + ".jsa\"";
    var setGcOpts = "set \"GC_OPTS=" + DEFAULT_GC_OPTION + "\"";
    var setHeapOpts = "set \"HEAP_OPTS=" + heapOptions + "\"";
    var clearGcOpts = "if defined JAVA_OPTS echo.%JAVA_OPTS%| findstr /R /C:\"-XX:+Use.*GC\" >nul && set \"GC_OPTS=\"";
    var clearHeapOpts = "if defined JAVA_OPTS echo.%JAVA_OPTS%| findstr /C:\"-Xms\" /C:\"-Xmx\" >nul && set \"HEAP_OPTS=\"";
    var javaCommand = Stream.of("java", "%GC_OPTS%", NATIVE_ACCESS_OPTION, "%CDS_OPTS%", otherOptions, "%HEAP_OPTS%",
        "%JAVA_OPTS%", "-cp", "\"%IDRIS2_CLASSPATH%\"", mainClass, "%*")
      .filter(Launcher::isNotNullOrEmpty)
      .collect(joining(" "));
    Files.write(exe.toPath(), content(batHeader, setAppDir, setClasspath, appendClasspath, clearCdsOpts, setCdsOpts,
      setGcOpts, setHeapOpts, clearGcOpts, clearHeapOpts, javaCommand));
  }

  private static void writePosix(String directoryName, String fileName, String mainClass, String heapOptions,
                                 String otherOptions) throws IOException {
    var shExe = new File(directoryName, fileName);
    var shHeader = "#!/bin/sh";
    var setAppDir = "APP_DIR=\"`dirname \"$0\"`/" + fileName + "_app\"";
    // `${IDRIS2_JVM_CLASSPATH:+:$IDRIS2_JVM_CLASSPATH}` appends `:<value>` only when the env var is
    // set and non-empty (so no stray trailing ':'), letting a project's dependency jars (resolved by
    // Maven/Gradle/the IDE) join the runtime classpath without editing the generated launcher.
    // Jars only: a directory entry would prevent CDS archive dumping.
    var classpath = "\"$APP_DIR/*${IDRIS2_JVM_CLASSPATH:+:$IDRIS2_JVM_CLASSPATH}\"";
    // CDS only applies when the classpath is exactly the app jars: an IDRIS2_JVM_CLASSPATH entry
    // pointing at a class directory would make every run fail the archive dump, noisily.
    var clearCdsOpts = "CDS_OPTS=\"\"";
    var setCdsOpts = "[ -n \"$IDRIS2_JVM_CLASSPATH\" ] || CDS_OPTS=\"-Xlog:cds*=off -XX:+AutoCreateSharedArchive"
      + " -XX:SharedArchiveFile=$APP_DIR/" + fileName + ".jsa\"";
    var setGcOpts = "GC_OPTS=\"" + DEFAULT_GC_OPTION + "\"";
    var setHeapOpts = "HEAP_OPTS=\"" + heapOptions + "\"";
    var clearGcOpts = "case \"$JAVA_OPTS\" in *-XX:+Use*GC*) GC_OPTS=\"\" ;; esac";
    var clearHeapOpts = "case \"$JAVA_OPTS\" in *-Xms*|*-Xmx*) HEAP_OPTS=\"\" ;; esac";
    var javaCommand = Stream.of("java", "$GC_OPTS", NATIVE_ACCESS_OPTION, "$CDS_OPTS", otherOptions, "$HEAP_OPTS",
        "$JAVA_OPTS", "-cp", classpath, mainClass, "\"$@\"")
      .filter(Launcher::isNotNullOrEmpty)
      .collect(joining(" "));
    Files.write(shExe.toPath(), content(shHeader, setAppDir, clearCdsOpts, setCdsOpts, setGcOpts, setHeapOpts,
      clearGcOpts, clearHeapOpts, javaCommand));
    if (!"windows".equals(getOsName())) {
      setPosixFilePermissions(shExe.toPath(), PosixFilePermissions.fromString("rwxr-xr-x"));
    }
  }

  private static boolean isNotNullOrEmpty(String value) {
    return value != null && !value.isEmpty();
  }

  private static byte[] content(String... lines) {
    return String.join(lineSeparator(), lines).getBytes(UTF_8);
  }
}
