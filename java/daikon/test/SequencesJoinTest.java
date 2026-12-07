package daikon.test;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;

import daikon.Daikon;
import daikon.PrintInvariants;
import daikon.config.Configuration;
import daikon.derive.binary.SequencesJoin;
import daikon.inv.unary.sequence.NoDuplicates;
import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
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
   * {@code count}, an {@code int} field {@code size}, {@code double} fields {@code weight} and
   * {@code offset}, and an {@code Item} field {@code next}.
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
          "variable items[..].offset",
          "  var-kind field offset",
          "  enclosing-var items[..]",
          "  array 1",
          "  dec-type double[]",
          "  rep-type double[]",
          "variable items[..].next",
          "  var-kind field next",
          "  enclosing-var items[..]",
          "  array 1",
          "  dec-type Item[]",
          "  rep-type hashcode[]",
          "");

  /**
   * True if {@link PrintInvariants#dkconfig_print_all} was true before this test. {@link
   * #runDaikon} sets that option to true.
   */
  private boolean savedPrintAll;

  /** True if {@link SequencesJoin#dkconfig_enabled} was true before this test. */
  private boolean savedSequencesJoinEnabled;

  /** True if {@link NoDuplicates#dkconfig_enabled} was true before this test. */
  private boolean savedNoDuplicatesEnabled;

  /**
   * Enables the SequencesJoin derivation and the NoDuplicates invariant, and resets the static
   * fields that Daikon sets.
   */
  @Before
  public void setUp() {
    PrintInvariants.cleanup();
    savedPrintAll = PrintInvariants.dkconfig_print_all;
    savedSequencesJoinEnabled = SequencesJoin.dkconfig_enabled;
    savedNoDuplicatesEnabled = NoDuplicates.dkconfig_enabled;
    SequencesJoin.dkconfig_enabled = true;
    NoDuplicates.dkconfig_enabled = true;
  }

  /**
   * Restores the configuration options that {@link #setUp} and {@link #runDaikon} set, and resets
   * the static fields that Daikon sets.
   */
  @After
  public void tearDown() {
    PrintInvariants.cleanup();
    Configuration.getInstance()
        .apply("daikon.PrintInvariants.print_all", String.valueOf(savedPrintAll));
    SequencesJoin.dkconfig_enabled = savedSequencesJoinEnabled;
    NoDuplicates.dkconfig_enabled = savedNoDuplicatesEnabled;
  }

  /** The values of the {@code count} field of the elements of {@code items}. */
  private static final int[] COUNTS = {0, 1, 0, 1, -1};

  /**
   * The values of the {@code size} field of the elements of {@code items}. The (count, size) pairs
   * are distinct, though neither {@link #COUNTS} nor this array is. The pairs (0, 256) and (1, 0)
   * have the same hash code if a hash function computes {@code (count << 8) + size}. The pairs (0,
   * 256) and (-1, 256) have the same hash code if a hash function uses {@link Long#hashCode} for
   * each count. Each of the values in the pair (0, 0) has hash code 0, and Daikon reads a join
   * element of 0 as null.
   */
  private static final int[] SIZES = {256, 0, 0, 256, 256};

  /**
   * The values of the {@code offset} field of the elements of {@code items}, as they appear in a
   * data trace file. The (count, offset) pairs (0, 0.0) and (0, -0.0) are duplicates, because
   * {@code 0.0 == -0.0}, though 0.0 and -0.0 have different {@link Double#hashCode}s.
   */
  private static final String[] OFFSETS = {"0.0", "1.0", "-0.0", "2.0", "3.0"};

  /**
   * Returns the value of the {@code name} field of the element of {@code items} that corresponds to
   * element {@code j} of {@link #COUNTS}, as it appears in a data trace file. The names that
   * correspond to the two elements of {@link #COUNTS} that are 0 are null and the empty string,
   * which both have hash code 0; every other name is a distinct non-empty string.
   *
   * @param j the index into {@link #COUNTS} of the element
   * @param n a number that makes the name distinct from the other non-empty names
   * @return the value of the {@code name} field, as it appears in a data trace file
   */
  private static String name(int j, int n) {
    switch (j) {
      case 0:
        return "null";
      case 2:
        return "\"\"";
      default:
        return "\"n" + n + "\"";
    }
  }

  /**
   * Returns the value of the {@code next} field of the element of {@code items} that corresponds to
   * element {@code j} of {@link #COUNTS}, as it appears in a data trace file. The value is null,
   * which a data trace file represents as 0, exactly when the {@code name} field is null.
   *
   * @param j the index into {@link #COUNTS} of the element
   * @param n a number that makes the value distinct from the other non-null values
   * @return the value of the {@code next} field, as it appears in a data trace file
   */
  private static String next(int j, int n) {
    return (j == 0) ? "0" : String.valueOf(5000 + n);
  }

  /**
   * Returns the samples of a data trace file for {@link #DECLS}. In each sample, {@code items} has
   * one element for each element of {@link #COUNTS}. The elements come from {@link #COUNTS}, {@link
   * #SIZES}, and {@link #OFFSETS}, rotated by a different amount in each sample. No element of
   * {@code items} is null.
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
      StringBuilder offsets = new StringBuilder();
      StringBuilder nexts = new StringBuilder();
      for (int i = 0; i < COUNTS.length; i++) {
        String separator = (i == 0) ? "" : " ";
        int j = (i + sample) % COUNTS.length;
        hashcodes.append(separator).append(100 * sample + i + 1);
        names.append(separator).append(name(j, sample + i));
        counts.append(separator).append(COUNTS[j]);
        sizes.append(separator).append(SIZES[j]);
        weights.append(separator).append(sample + i + 0.5);
        offsets.append(separator).append(OFFSETS[j]);
        nexts.append(separator).append(next(j, sample + i));
      }
      sb.append(String.format("%nC.p:::POINT%n"));
      sb.append(String.format("items%n%d%n1%n", 1000 + sample));
      sb.append(String.format("items[..]%n[%s]%n1%n", hashcodes));
      sb.append(String.format("items[..].name%n[%s]%n1%n", names));
      sb.append(String.format("items[..].count%n[%s]%n1%n", counts));
      sb.append(String.format("items[..].size%n[%s]%n1%n", sizes));
      sb.append(String.format("items[..].weight%n[%s]%n1%n", weights));
      sb.append(String.format("items[..].offset%n[%s]%n1%n", offsets));
      sb.append(String.format("items[..].next%n[%s]%n1%n", nexts));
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

    Common.captureStdout(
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
    return Common.captureStdout(
        () ->
            PrintInvariants.mainHelper(
                new String[] {
                  "--config_option", "daikon.PrintInvariants.print_all=true", invFile.toString()
                }));
  }

  /**
   * Daikon joins sequences of strings, integers, and doubles, and it detects that the join of two
   * sequences has no duplicates even when each of the two sequences has duplicates. A join element
   * is not null unless both of its elements are null, and a null element differs from an element
   * whose hash code is 0, such as the empty string. A 0 element of a hashcode[] sequence is null,
   * but a 0 element of an int[] sequence is not. The codes of -1 and 0 differ, and the codes of
   * -0.0 and 0.0 are the same.
   */
  @Test
  public void testJoins() throws Exception {
    List<String> lines = runDaikon();
    String output = String.join(System.lineSeparator(), lines);
    assertTrue(output, lines.contains("join(items[].name,items[].count) contains no duplicates"));
    assertTrue(output, lines.contains("join(items[].count,items[].weight) contains no duplicates"));
    assertTrue(output, lines.contains("join(items[].count,items[].size) contains no duplicates"));
    assertTrue(output, lines.contains("join(items[].count,items[].offset) elements != null"));
    assertFalse(
        output, lines.contains("join(items[].count,items[].offset) contains no duplicates"));
    assertTrue(output, lines.contains("join(items[].count,items[].size) elements != null"));
    assertTrue(output, lines.contains("join(items[].count,items[].next) elements != null"));
    assertFalse(output, lines.contains("join(items[].name,items[].next) elements != null"));
  }
}
