package daikon.chicory;

import daikon.Daikon;
import daikon.FileIO;
import daikon.plumelib.util.EntryReader;
import daikon.plumelib.util.EntryReader.CommentFormat;
import daikon.plumelib.util.EntryReader.EntryFormat;
import daikon.plumelib.util.FilesPlume;
import java.io.File;
import java.io.IOException;
import java.io.Reader;
import java.io.UncheckedIOException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Set;
import java.util.regex.Pattern;
import org.checkerframework.checker.interning.qual.UsesObjectEquals;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.SideEffectFree;
import org.checkerframework.dataflow.qual.TerminatesExecution;

/**
 * Reads declaration files and provides methods to access the information within them. A declaration
 * file consists of header records, such as "decl-version 2.0", followed by a number of program
 * points and the variables for each program point. Only version 2.0 declaration files are
 * supported.
 *
 * <p>DeclReader parses only the records that its clients need. A DeclReader that is created for
 * rewriting also retains the text of every declaration, so a client can write a declaration with
 * some of its records changed. If the header record "var-comparability none" precedes a
 * declaration, then the comparabilities in that declaration are ignored.
 */
public class DeclReader {

  /**
   * If false, this reader skips everything other than program point declarations; within a
   * declaration, it ignores extra tokens at the end of a "variable" or "comparability" record; and
   * a later declaration of a program point, of a variable, or of a comparability replaces an
   * earlier one.
   *
   * <p>If true, this reader retains the text of every declaration, and it rejects input that cannot
   * be faithfully rewritten.
   *
   * <p>In either case, this reader does not check the records of a declaration other than the
   * "ppt", "variable", "dec-type", "rep-type", and "comparability" records.
   *
   * <p>Input cannot be faithfully rewritten if it is not a version 2.0 declaration file, or if it
   * contains samples/records (as appear in a .dtrace file) that are neither header records nor
   * declarations, a header record that appears more than once, a program point that is declared
   * more than once, a variable that is declared more than once in a program point, a variable with
   * more than one comparability record, or extra tokens at the end of a "variable" or
   * "comparability" record.
   */
  private final boolean forRewriting;

  /** Map from ppt name to corresponding DeclPpt, in the order the ppts appear in the input. */
  public HashMap<String, DeclPpt> ppts = new LinkedHashMap<>();

  /**
   * The header records, such as "decl-version 2.0", in the order they appear in the input. In each
   * record, the tokens are separated by a single space; comments and blank lines are omitted. A
   * "ListImplementors" record consists of its lines, separated by line separators.
   */
  public List<String> header = new ArrayList<>();

  /** The keywords of the header records. */
  private static final Set<String> HEADER_KEYWORDS = new HashSet<>(FileIO.header_keywords);

  /**
   * The keywords of the records that are permitted only within a variable. The keywords "parent"
   * and "flags" are omitted, because they are also permitted before the first variable.
   */
  private static final Set<String> VARIABLE_KEYWORDS =
      new HashSet<>(
          Arrays.asList(
              "var-kind",
              "enclosing-var",
              "reference-type",
              "array",
              "function-args",
              "rep-type",
              "dec-type",
              "lang-flags",
              "comparability",
              "constant",
              "min-value",
              "max-value",
              "min-length",
              "max-length",
              "valid-values"));

  /**
   * True if the most recent "var-comparability" header record in the file being read is
   * "var-comparability none".
   */
  private boolean comparabilityNone = false;

  /** Matches a run of whitespace. */
  private static final Pattern WHITESPACE = Pattern.compile("\\s+");

  /** Information about variables within a program point. */
  public static class DeclVarInfo {
    public String name;
    public String type;
    public String rep_type;

    /**
     * The comparability, such as "3" or "3[4]"; null if there is no comparability record, which
     * means that the variable is comparable to every other variable.
     */
    public @Nullable String comparability;

    public int index;

    /**
     * The lines of the declaration, starting with the "variable" line; empty unless the declaration
     * was read for rewriting (see {@link DeclReader#forRewriting}).
     */
    public List<String> lines;

    /** The index in {@link #lines} of the comparability record, or -1 if there is none. */
    public int comparabilityLineIndex;

    /**
     * Creates a new DeclVarInfo.
     *
     * @param name the variable name
     * @param type the declared type
     * @param rep_type the representation type
     * @param comparability the comparability, or null
     * @param index the index of the variable within its program point
     * @param lines the lines of the declaration
     * @param comparabilityLineIndex the index in {@code lines} of the comparability record, or -1
     */
    public DeclVarInfo(
        String name,
        String type,
        String rep_type,
        @Nullable String comparability,
        int index,
        List<String> lines,
        int comparabilityLineIndex) {
      this.name = name;
      this.type = type;
      this.rep_type = rep_type;
      this.comparability = comparability;
      this.index = index;
      this.lines = lines;
      this.comparabilityLineIndex = comparabilityLineIndex;
    }

    /**
     * Returns the variable's name.
     *
     * @return the variable's name
     */
    public String get_name() {
      return name;
    }

    /**
     * Returns the comparability value from the decl file.
     *
     * @return the comparability value, or null if there is none
     */
    public @Nullable String get_comparability() {
      return comparability;
    }

    @SideEffectFree
    @Override
    public String toString(@GuardSatisfied DeclVarInfo this) {
      return String.format("%s [%s] %s", type, rep_type, name);
    }
  }

  /**
   * Information about the program point that is contained in the decl file. This consists of the
   * ppt name and a list of the declared variables.
   */
  @UsesObjectEquals
  public static class DeclPpt {
    /** Program point name. */
    public String name;

    /** The file in which this declaration appears. */
    public String filename;

    /**
     * The lines of the declaration that precede the first variable, starting with the "ppt" line
     * (whose whitespace is normalized to "ppt " followed by the name); empty unless the declaration
     * was read for rewriting (see {@link DeclReader#forRewriting}).
     */
    public List<String> declHeaderLines;

    /** Map from variable name to corresponding DeclVarInfo, in declaration order. */
    public HashMap<String, DeclVarInfo> vars = new LinkedHashMap<>();

    /**
     * DeclPpt constructor.
     *
     * @param name program point name
     * @param filename the file in which this declaration appears
     * @param forRewriting if true, retain the text of the declaration
     */
    public DeclPpt(String name, String filename, boolean forRewriting) {
      this.name = name;
      this.filename = filename;
      // Avoid allocating a list per program point when the lines are not retained.
      this.declHeaderLines = forRewriting ? new ArrayList<>() : Collections.emptyList();
    }

    /**
     * Read a single variable declaration from decl_file. The file must be positioned immediately
     * before the variable name.
     *
     * @param decl_file where to read data from
     * @param forRewriting if true, retain the text of the declaration and reject input that cannot
     *     be faithfully rewritten; see {@link DeclReader#forRewriting}
     * @return DeclVarInfo for the program point variable
     * @throws IOException if there is trouble reading the file
     */
    public DeclVarInfo read_var(EntryReader decl_file, boolean forRewriting) throws IOException {

      String firstLine = decl_file.readLine();
      if (firstLine == null) {
        reportFileError(decl_file, "Expected \"variable <VARNAME>\", found end of file");
      }
      String[] firstTokens = tokenize(firstLine);
      if (!(firstTokens[0].equals("variable")
          && (forRewriting ? firstTokens.length == 2 : firstTokens.length >= 2))) {
        reportFileError(decl_file, "Expected \"variable <VARNAME>\", found \"" + firstLine + "\"");
      }
      String varName = firstTokens[1];
      DeclVarInfo previous = vars.get(varName);
      // The location of the "variable" record.  The EntryReader cannot report a location after the
      // end of the input, where a missing record is detected.
      String varLocation = decl_file.getFileName() + " line " + decl_file.getLineNumber();
      if (forRewriting && previous != null) {
        reportFileError(decl_file, "Variable " + varName + " declared twice in ppt " + name);
      }

      // Avoid allocating a list per variable when the lines are not retained.
      List<String> lines = forRewriting ? new ArrayList<>() : Collections.emptyList();
      if (forRewriting) {
        lines.add(firstLine);
      }
      String type = null;
      String rep_type = null;
      String comparability = null;
      int comparabilityLineIndex = -1;

      // read variable data records until next variable or blank line
      String record = decl_file.readLine();
      while ((record != null) && !record.trim().isEmpty()) {
        String[] tokens = tokenize(record);
        String keyword = tokens[0];
        if (keyword.equals("variable")) {
          break;
        }
        if (startsBlock(keyword)) {
          reportFileError(
              decl_file, "Unexpected record \"" + record.trim() + "\" in variable " + varName);
        }
        if (forRewriting) {
          lines.add(record);
        }
        switch (keyword) {
          case "dec-type" -> {
            if (tokens.length < 2) {
              reportFileError(decl_file, "\"dec-type\" not followed by a type");
            }
            type = recordValue(tokens);
          }
          case "rep-type" -> {
            if (tokens.length < 2) {
              reportFileError(decl_file, "\"rep-type\" not followed by a type");
            }
            rep_type = recordValue(tokens);
          }
          case "comparability" -> {
            if (forRewriting && comparability != null) {
              reportFileError(decl_file, "Multiple comparability records for variable " + varName);
            }
            if (forRewriting ? tokens.length != 2 : tokens.length < 2) {
              reportFileError(
                  decl_file, "Malformed comparability record \"" + record.trim() + "\"");
            }
            comparability = tokens[1];
            if (forRewriting) {
              comparabilityLineIndex = lines.size() - 1;
            }
          }
        }
        // All other record types (such as flags and enclosing-var) are not parsed, because no
        // client needs them.
        record = decl_file.readLine();
      }
      // push back the variable or blank line record
      if (record != null) {
        decl_file.putback(record);
      }

      if (type == null) {
        throw new Daikon.UserError("No dec-type for variable " + varName + " at " + varLocation);
      }
      if (rep_type == null) {
        throw new Daikon.UserError("No rep-type for variable " + varName + " at " + varLocation);
      }

      // I don't see the point of this interning.  No code seems to take
      // advantage of it.  Is it just for space?  -MDE
      DeclVarInfo var =
          new DeclVarInfo(
              varName.intern(),
              type.intern(),
              rep_type.intern(),
              (comparability == null) ? null : comparability.intern(),
              // A later declaration of a variable replaces an earlier one, in the same position.
              (previous == null) ? vars.size() : previous.index,
              lines,
              comparabilityLineIndex);
      vars.put(varName, var);
      return var;
    }

    /**
     * Returns the DeclVarInfo named var_name or null if it doesn't exist.
     *
     * @param var_name a variable name
     * @return DeclVarInfo for the given variable
     */
    public @Nullable DeclVarInfo find_var(String var_name) {
      return vars.get(var_name);
    }

    /**
     * Returns the ppt name.
     *
     * @return the program point name
     */
    public String get_name() {
      return name;
    }

    /**
     * Returns the name without the :::EXIT, :::ENTER, etc.
     *
     * @return the program point name
     */
    public String get_short_name() {
      return name.replaceFirst(":::.*", "");
    }

    /**
     * Returns the value of a record: its tokens other than the keyword, separated by single spaces.
     *
     * @param tokens the tokens of a record, as returned by {@link DeclReader#tokenize}
     * @return the value of the record
     */
    private static String recordValue(String[] tokens) {
      return String.join(" ", Arrays.asList(tokens).subList(1, tokens.length));
    }

    @SideEffectFree
    @Override
    public String toString(@GuardSatisfied DeclPpt this) {
      return name;
    }
  }

  /**
   * Create a new DeclReader that does not retain the text of declarations and that skips everything
   * other than program point declarations.
   */
  public DeclReader() {
    this(false);
  }

  /**
   * Create a new DeclReader.
   *
   * @param forRewriting if true, retain the text of every declaration and reject input that cannot
   *     be faithfully rewritten; see {@link #forRewriting}
   */
  public DeclReader(boolean forRewriting) {
    this.forRewriting = forRewriting;
  }

  /**
   * Returns the whitespace-separated tokens of the given record. Like Daikon's parser of
   * declarations, it treats a double quote as an ordinary character.
   *
   * @param record a record, possibly with leading and trailing whitespace
   * @return the tokens of the record; a single empty string if the record is blank
   */
  public static String[] tokenize(String record) {
    return tokenize(record, 0);
  }

  /**
   * Splits a record into at most {@code limit} whitespace-separated tokens. If the record has more
   * tokens, the last token is the rest of the record, including any whitespace within it.
   *
   * @param record a record, possibly with leading and trailing whitespace
   * @param limit the maximum number of tokens, or 0 for no limit
   * @return the tokens of the record; a single empty string if the record is blank
   */
  private static String[] tokenize(String record, int limit) {
    return WHITESPACE.split(record.trim(), limit);
  }

  /**
   * Returns true if a record with the given keyword starts a declaration or a header record. Within
   * a declaration, such a record means that the blank line that ends the declaration is missing.
   *
   * @param keyword the first token of a record
   * @return true if a record with the given keyword starts a declaration or a header record
   */
  private static boolean startsBlock(String keyword) {
    return keyword.equals("ppt") || FileIO.header_keywords.contains(keyword);
  }

  /**
   * Returns the first whitespace-separated token of a record. This is cheaper than {@link
   * #tokenize}.
   *
   * @param record a record, possibly with leading and trailing whitespace
   * @return the first token of the record; the empty string if the record is blank
   */
  public static String firstToken(String record) {
    int length = record.length();
    int start = 0;
    while (start < length && Character.isWhitespace(record.charAt(start))) {
      start++;
    }
    int end = start;
    while (end < length && !Character.isWhitespace(record.charAt(end))) {
      end++;
    }
    return record.substring(start, end);
  }

  /**
   * Read declarations from the specified pathname.
   *
   * @param pathname a File for reading data
   * @throws IOException if there is trouble reading the file
   */
  public void read(File pathname) throws IOException {
    try (Reader reader = FilesPlume.newFileReader(pathname)) {
      read(reader, pathname.toString());
    }
  }

  /**
   * Read declarations from the specified reader, which is closed afterward.
   *
   * @param reader where to read data from
   * @param filename the name of the file being read, used in error messages
   * @throws IOException if there is trouble reading the file
   */
  public void read(Reader reader, String filename) throws IOException {
    try (EntryReader decl_file =
        new EntryReader(
            reader, filename, EntryFormat.DEFAULT, new CommentFormat("^(//|#).*"), null)) {
      boolean seenVersion2 = false;
      // The keywords of the header records read so far.
      Set<String> seenHeaderKeywords = new HashSet<>();
      comparabilityNone = false;
      for (String line = decl_file.readLine(); line != null; line = decl_file.readLine()) {
        // Most lines of a .dtrace file are skipped, so avoid tokenizing each line.
        String keyword = firstToken(line);
        if (keyword.isEmpty()) {
          continue;
        }
        // In a .dtrace file, a line that is exactly "ppt" is the name of a variable in a sample
        // record.  A rewriting reader rejects it in read_decl.
        if (keyword.equals("ppt") && (forRewriting || !line.trim().equals("ppt"))) {
          if (forRewriting && !seenVersion2) {
            reportFileError(decl_file, "Program point declaration precedes \"decl-version 2.0\"");
          }
          decl_file.putback(line);
          read_decl(decl_file);
          continue;
        }
        if (!forRewriting && !HEADER_KEYWORDS.contains(keyword)) {
          // Skip the record.  For example, it is a sample record in a .dtrace file.
          continue;
        }
        String record = String.join(" ", tokenize(line));
        if (HEADER_KEYWORDS.contains(keyword)) {
          if (forRewriting && !seenHeaderKeywords.add(keyword)) {
            reportFileError(decl_file, "Multiple \"" + keyword + "\" records");
          }
          switch (keyword) {
            case "decl-version" -> {
              if (forRewriting && !record.equals("decl-version 2.0")) {
                reportFileError(decl_file, "Unsupported \"" + record + "\"");
              }
              seenVersion2 = true;
            }
            case "var-comparability" -> {
              String[] tokens = tokenize(line);
              comparabilityNone = tokens.length >= 2 && tokens[1].equals("none");
            }
            case "ListImplementors" -> {
              // The names of the classes follow, one per line, up to a blank line.
              List<String> lines = new ArrayList<>();
              lines.add(record);
              for (String className = decl_file.readLine();
                  className != null && !className.trim().isEmpty();
                  className = decl_file.readLine()) {
                // A line that is exactly "ppt" is a class name in the unnamed package, not the
                // start of a declaration, which requires a program point name.
                if (startsBlock(firstToken(className)) && !className.trim().equals("ppt")) {
                  // The blank line that ends the list is missing.
                  if (forRewriting) {
                    reportFileError(
                        decl_file,
                        "Expected a class name or a blank line after \"ListImplementors\", found \""
                            + className.trim()
                            + "\"");
                  }
                  decl_file.putback(className);
                  break;
                }
                lines.add(className.trim());
              }
              record = String.join(System.lineSeparator(), lines);
            }
          }
          header.add(record);
        } else {
          // This reader is for rewriting, so it rejects the record.
          if (record.equals("DECLARE")) {
            reportFileError(decl_file, "Only version 2.0 declaration files are supported");
          }
          if (!seenVersion2) {
            reportFileError(decl_file, "Expected \"decl-version 2.0\", found \"" + record + "\"");
          }
          // For example, a sample record in a .dtrace file.
          reportFileError(decl_file, "Expected a declaration, found \"" + record + "\"");
        }
      }
      if (forRewriting && !seenVersion2) {
        // For example, the file is empty.  The EntryReader cannot report a file name or line
        // number after the end of the input.
        throw new Daikon.UserError("No \"decl-version 2.0\" record in " + filename);
      }
    } catch (UncheckedIOException e) {
      throw e.getCause();
    } catch (Daikon.UserError e) {
      throw e;
    } catch (RuntimeException e) {
      throw new Error("Error reading declaration file " + filename, e);
    }
  }

  /**
   * Reads a single program point declaration from decl_file.
   *
   * @param decl_file EntryReader for reading data
   * @return the program point declaration
   * @throws IOException if there is trouble reading the file
   */
  protected DeclPpt read_decl(EntryReader decl_file) throws IOException {

    // Read the name of the program point
    String firstLine = decl_file.readLine();
    if (firstLine == null) {
      reportFileError(decl_file, "File ends prematurely, expected \"ppt ...\"");
    }
    String[] tokens = tokenize(firstLine, 2);
    if (tokens.length != 2 || !tokens[0].equals("ppt")) {
      reportFileError(decl_file, "Expected \"ppt <PPTNAME>\", found \"" + firstLine + "\"");
    }
    String pptname = DaikonWriter.unescape(tokens[1]);
    if (forRewriting && !pptname.contains(":::")) {
      reportFileError(decl_file, "Program point name \"" + pptname + "\" does not contain \":::\"");
    }
    if (forRewriting && ppts.containsKey(pptname)) {
      reportFileError(decl_file, "Program point " + pptname + " declared twice");
    }
    DeclPpt ppt = new DeclPpt(pptname, decl_file.getFileName(), forRewriting);
    ppts.put(pptname, ppt);
    if (forRewriting) {
      // Normalize the whitespace, because Daikon recognizes a declaration only if its first line
      // starts with "ppt ".
      ppt.declHeaderLines.add("ppt " + tokens[1]);
    }

    // Read the records, such as ppt-type, that precede the first variable.
    String line = decl_file.readLine();
    while (line != null) {
      String keyword = firstToken(line);
      if (keyword.isEmpty() || keyword.equals("variable")) {
        break;
      }
      if (startsBlock(keyword) || VARIABLE_KEYWORDS.contains(keyword)) {
        reportFileError(
            decl_file,
            "Expected \"variable <VARNAME>\" or a blank line, found \"" + line.trim() + "\"");
      }
      if (forRewriting) {
        ppt.declHeaderLines.add(line);
      }
      line = decl_file.readLine();
    }

    // Read each of the variables in this program point.  The variables
    // are terminated by a blank line.
    while ((line != null) && !line.trim().isEmpty()) {
      decl_file.putback(line);
      DeclVarInfo var = ppt.read_var(decl_file, forRewriting);
      if (comparabilityNone) {
        var.comparability = null;
      }
      line = decl_file.readLine();
    }

    return ppt;
  }

  /**
   * Fetches program point declaration for the ppt_name argument.
   *
   * <p>This can return null. Example: when DynComp is run to compute comparability information, it
   * produces no information (not even a declaration) for the program points of classes that are
   * never loaded. But, Chicory outputs a declaration for every program point, and this lookup can
   * fail when using the --comparability-file=... command-line argument with a file produced by
   * DynComp.
   *
   * @param ppt_name name of Ppt to fetch
   * @return the program point declaration
   */
  public @Nullable DeclPpt find_ppt(String ppt_name) {
    return ppts.get(ppt_name);
  }

  /**
   * Report an error while reading from an EntryReader, with file name and line number.
   *
   * @param er an EntryReader, from which file name and line number are obtained
   * @param message the error message
   */
  @TerminatesExecution
  private static void reportFileError(EntryReader er, String message) {
    throw new Daikon.UserError(message + " at " + er.getFileName() + " line " + er.getLineNumber());
  }
}
