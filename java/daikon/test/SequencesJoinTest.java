package daikon.test;

import static org.junit.Assert.assertTrue;

import daikon.Daikon;
import daikon.PrintInvariants;
import daikon.config.Configuration;
import daikon.derive.binary.SequencesJoin;
import daikon.inv.unary.sequence.NoDuplicates;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.Arrays;
import java.util.List;
import org.junit.After;
import org.junit.Before;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

/**
 * Tests the {@link SequencesJoin} derivation, which Daikon creates for two fields of the elements
 * of the same array, such as {@code items[..].name} and {@code items[..].count}.
 */
public class SequencesJoinTest {

  /** A temporary directory for the input and output files of Daikon. */
  @Rule public TemporaryFolder tmpFolder = new TemporaryFolder();

  /**
   * The declarations of a program point {@code C.p:::POINT} whose variable {@code items} is an
   * array of objects. Each element has a {@code String} field {@code name}, an {@code int} field
   * {@code count}, an {@code int} field {@code size}, and a {@code double} field {@code weight}.
   */
  private static final String DECLS =
      String.join(
          System.lineSeparator(),
          "decl-version 2.0",
          "var-comparability none",
          "",
          "ppt C.p:::POINT",
          "ppt-type point",
          "variable items",
          "  var-kind variable",
          "  dec-type Item[]",
          "  rep-type hashcode",
          "variable items[..]",
          "  var-kind array",
          "  enclosing-var items",
          "  array 1",
          "  dec-type Item[]",
          "  rep-type hashcode[]",
          "variable items[..].name",
          "  var-kind field name",
          "  enclosing-var items[..]",
          "  array 1",
          "  dec-type java.lang.String[]",
          "  rep-type java.lang.String[]",
          "variable items[..].count",
          "  var-kind field count",
          "  enclosing-var items[..]",
          "  array 1",
          "  dec-type int[]",
          "  rep-type int[]",
          "variable items[..].size",
          "  var-kind field size",
          "  enclosing-var items[..]",
          "  array 1",
          "  dec-type int[]",
          "  rep-type int[]",
          "variable items[..].weight",
          "  var-kind field weight",
          "  enclosing-var items[..]",
          "  array 1",
          "  dec-type double[]",
          "  rep-type double[]",
          "");

  /**
   * The value of {@link PrintInvariants#dkconfig_print_all} before this test, which {@link
   * #runDaikon} sets to true.
   */
  private boolean savedPrintAll;

  /**
   * Enables the SequencesJoin derivation and the NoDuplicates invariant, and resets the static
   * fields that Daikon sets.
   */
  @Before
  public void setUp() {
    PrintInvariants.cleanup();
    savedPrintAll = PrintInvariants.dkconfig_print_all;
    SequencesJoin.dkconfig_enabled = true;
    NoDuplicates.dkconfig_enabled = true;
  }

  /**
   * Disables the SequencesJoin derivation and the NoDuplicates invariant, restores {@link
   * PrintInvariants#dkconfig_print_all}, and resets the static fields that Daikon sets.
   */
  @After
  public void tearDown() {
    PrintInvariants.cleanup();
    Configuration.getInstance()
        .apply("daikon.PrintInvariants.print_all", String.valueOf(savedPrintAll));
    SequencesJoin.dkconfig_enabled = false;
    NoDuplicates.dkconfig_enabled = false;
  }

  /** The values of the {@code count} field of the elements of {@code items}. */
  private static final int[] COUNTS = {0, 1, 0, 1};

  /**
   * The values of the {@code size} field of the elements of {@code items}. The (count, size) pairs
   * are distinct, though neither {@link #COUNTS} nor this array is. The pairs (0, 256) and (1, 0)
   * have the same hash code if a hash function computes {@code (count << 8) + size}.
   */
  private static final int[] SIZES = {256, 0, 0, 256};

  /**
   * Returns the samples of a data trace file for {@link #DECLS}. In each sample, {@code items} has
   * four elements, which come from {@link #COUNTS} and {@link #SIZES}, rotated by a different
   * amount in each sample.
   *
   * @return the contents of a data trace file
   */
  private static String dtrace() {
    StringBuilder sb = new StringBuilder();
    for (int sample = 0; sample < 30; sample++) {
      StringBuilder hashcodes = new StringBuilder();
      StringBuilder names = new StringBuilder();
      StringBuilder counts = new StringBuilder();
      StringBuilder sizes = new StringBuilder();
      StringBuilder weights = new StringBuilder();
      for (int i = 0; i < COUNTS.length; i++) {
        String separator = (i == 0) ? "" : " ";
        int j = (i + sample) % COUNTS.length;
        hashcodes.append(separator).append(100 * sample + i);
        names.append(separator).append("\"n").append(sample + i).append("\"");
        counts.append(separator).append(COUNTS[j]);
        sizes.append(separator).append(SIZES[j]);
        weights.append(separator).append(sample + i + 0.5);
      }
      sb.append(String.format("%nC.p:::POINT%n"));
      sb.append(String.format("items%n%d%n1%n", 1000 + sample));
      sb.append(String.format("items[..]%n[%s]%n1%n", hashcodes));
      sb.append(String.format("items[..].name%n[%s]%n1%n", names));
      sb.append(String.format("items[..].count%n[%s]%n1%n", counts));
      sb.append(String.format("items[..].size%n[%s]%n1%n", sizes));
      sb.append(String.format("items[..].weight%n[%s]%n1%n", weights));
    }
    return sb.toString();
  }

  /**
   * Runs Daikon on {@link #DECLS} and {@link #dtrace}, then runs PrintInvariants on the invariant
   * file that Daikon writes, and returns the lines that PrintInvariants prints. PrintInvariants
   * prints every invariant that Daikon did not falsify, including those that its filters would
   * otherwise omit.
   *
   * @return the lines that PrintInvariants prints to standard output
   * @throws Exception if Daikon or PrintInvariants cannot read or write a file
   */
  private List<String> runDaikon() throws Exception {
    File declsFile = tmpFolder.newFile("test.decls");
    Files.write(declsFile.toPath(), DECLS.getBytes(StandardCharsets.UTF_8));
    File dtraceFile = tmpFolder.newFile("test.dtrace");
    Files.write(
        dtraceFile.toPath(), ("decl-version 2.0" + dtrace()).getBytes(StandardCharsets.UTF_8));
    File invFile = new File(tmpFolder.getRoot(), "test.inv.gz");

    captureStdout(
        () ->
            Daikon.mainHelper(
                new String[] {
                  "--no_show_progress",
                  "-o",
                  invFile.toString(),
                  declsFile.toString(),
                  dtraceFile.toString()
                }));
    PrintInvariants.cleanup();
    return captureStdout(
        () ->
            PrintInvariants.mainHelper(
                new String[] {
                  "--config_option", "daikon.PrintInvariants.print_all=true", invFile.toString()
                }));
  }

  /** A computation that can throw an exception. */
  @FunctionalInterface
  private interface ThrowingRunnable {
    /**
     * Runs the computation.
     *
     * @throws Exception if the computation throws an exception
     */
    void run() throws Exception;
  }

  /**
   * Runs {@code computation} and returns the lines that it prints to standard output.
   *
   * @param computation a computation
   * @return the lines that {@code computation} prints to standard output
   * @throws Exception if {@code computation} throws an exception
   */
  private static List<String> captureStdout(ThrowingRunnable computation) throws Exception {
    PrintStream oldOut = System.out;
    ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    try (PrintStream newOut = new PrintStream(bytes, true, StandardCharsets.UTF_8)) {
      System.setOut(newOut);
      computation.run();
    } finally {
      System.setOut(oldOut);
    }
    return Arrays.asList(bytes.toString(StandardCharsets.UTF_8).split("\\R"));
  }

  /**
   * Daikon joins sequences of strings, integers, and doubles, and it detects that the join of two
   * sequences has no duplicates even when each of the two sequences has duplicates.
   */
  @Test
  public void testJoins() throws Exception {
    List<String> lines = runDaikon();
    String output = String.join(System.lineSeparator(), lines);
    assertTrue(output, lines.contains("join(items[].name,items[].count) contains no duplicates"));
    assertTrue(output, lines.contains("join(items[].count,items[].weight) contains no duplicates"));
    assertTrue(output, lines.contains("join(items[].count,items[].size) contains no duplicates"));
  }
}
