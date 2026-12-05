package daikon.split;

import daikon.split.misc.CallerContextSplitter;
import java.io.File;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.StringTokenizer;
import java.util.TreeSet;
import java.util.logging.Logger;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.KeyFor;
import org.checkerframework.dataflow.qual.SideEffectFree;
import org.plumelib.util.EntryReader;

/**
 * This factory creates Splitters from map files. The splitters partition the data based upon the
 * the caller (i.e., which static callgraph edge was taken).
 */
public class ContextSplitterFactory {

  /** Do not instantiate. */
  private ContextSplitterFactory() {
    throw new UnsupportedOperationException("Do not instantiate");
  }

  /** Debug tracer. */
  public static final Logger debug = Logger.getLogger("daikon.split.ContextSplitterFactory");

  /** Callsite granularity at the line level. */
  public static final int GRAIN_LINE = 0;

  /** Callsite granularity at the method level. */
  public static final int GRAIN_METHOD = 1;

  /** Callsite granularity at the class level. */
  public static final int GRAIN_CLASS = 2;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /**
   * Enumeration (integer). Specifies the granularity to use for callsite splitter processing. (That
   * is, for creating invariants for a method that are dependent on where the method was called
   * from.) 0 is line-level granularity; 1 is method-level granularity; 2 is class-level
   * granularity.
   */
  public static int dkconfig_granularity = GRAIN_METHOD;

  /**
   * Read all the map files in the given collection, create callsite splitters from them, and put
   * the splitters into SplitterList.
   *
   * @param files set of File objects to read from
   * @param grain one of the GRAIN constants defined in this class
   */
  public static void load_mapfiles_into_splitterlist(Collection<File> files, int grain) {
    for (File file : files) {
      String filename = file.getName();

      System.out.print("."); // show progress
      debug.fine("Reading mapfile " + filename);

      PptNameAndSplitters[] splitters;
      try {
        MapfileEntry[] entries = parse_mapfile(file);
        splitters = make_context_splitters(entries, grain);
      } catch (IOException e) {
        throw new UncheckedIOException("problem reading " + file, e);
      }

      for (int j = 0; j < splitters.length; j++) {
        PptNameAndSplitters nas = splitters[j];
        SplitterList.put(nas.ppt_name, nas.splitters);
      }
    }
  }

  /**
   * A map file entry, which describes one call site. The examples below come from this map file
   * line, in which the first space is a tab:
   *
   * <pre>{@code
   * 0x85c2e8c PC.RPStack get [PC/RPStack.java:156:29] -> "getCons" [(I)LPC/Cons;] PC.RP meth
   * }</pre>
   *
   * @param id the id of the call site, such as 0x85c2e8c
   * @param fromclass the class that contains the call site, such as "PC.RPStack"
   * @param frommeth the method that contains the call site, such as "get"
   * @param fromfile the file that contains the call site, such as "PC/RPStack.java"
   * @param fromline the line number of the call site, such as 156
   * @param fromcol the column number of the call site, such as 29
   * @param toexpr the call expression, without its quotation marks, such as "getCons"
   * @param toargs the JVM method descriptor of the callee in square brackets, giving its argument
   *     types and its return type, such as "[(I)LPC/Cons;]"
   * @param toclass the class of the callee, such as "PC.RP"
   * @param tometh the callee, such as "meth"
   */
  public record MapfileEntry(
      long id,
      String fromclass,
      String frommeth,
      String fromfile,
      long fromline,
      long fromcol,
      String toexpr,
      String toargs,
      String toclass,
      String tometh) {}

  /** Read and parse a map file. */
  public static MapfileEntry[] parse_mapfile(File mapfile) throws IOException {
    ArrayList<MapfileEntry> result = new ArrayList<>();

    try (EntryReader er = new EntryReader(mapfile.toString())) {
      for (String reader_line : er) {
        String line = reader_line;
        // Remove comments, skip blank lines
        {
          int hash = line.indexOf('#');
          if (hash >= 0) {
            line = line.substring(0, hash);
          }
          line = line.trim();
          if (line.length() == 0) {
            continue;
          }
        }

        // Example line:
        // 0x85c2e8c PC.RPStack get [PC/RPStack.java:156:29] -> "getCons" [(I)LPC/Cons;] PC.RP meth
        // where this ^ is a tab and the rest are single spaces
        long id;
        String fromclass;
        String frommeth;
        String fromfile;
        long fromline;
        long fromcol;
        String toexpr;
        String toargs;
        String toclass;
        String tometh;

        int tab = line.indexOf('\t');
        int arrow = line.indexOf(" -> ");
        assert tab >= 0;
        assert arrow >= tab;

        id = Long.decode(line.substring(0, tab)).longValue();

        // parse "called from" data
        {
          StringTokenizer tok = new StringTokenizer(line.substring(tab + 1, arrow));
          fromclass = tok.nextToken();
          frommeth = tok.nextToken();
          String temp = tok.nextToken();
          assert temp.startsWith("[");
          assert temp.endsWith("]");
          temp = temp.substring(1, temp.length() - 1);
          int one = temp.indexOf(':');
          int two = temp.lastIndexOf(':');
          fromfile = temp.substring(0, one);
          fromline = Integer.parseInt(temp.substring(one + 1, two));
          fromcol = Integer.parseInt(temp.substring(two + 1));
          assert !tok.hasMoreTokens();
        }

        // parse "call into" data
        {
          String to = line.substring(arrow + 4); // 4: " -> "
          assert to.startsWith("\"") : to;
          int endquote = to.indexOf("\" ", 1);
          toexpr = to.substring(1, endquote);
          StringTokenizer tok = new StringTokenizer(to.substring(endquote + 1));
          toargs = tok.nextToken();
          toclass = tok.nextToken();
          tometh = tok.nextToken();
          assert !tok.hasMoreTokens();
        }

        MapfileEntry entry =
            new MapfileEntry(
                id, fromclass, frommeth, fromfile, fromline, fromcol, toexpr, toargs, toclass,
                tometh);

        result.add(entry);
      }
    } catch (NumberFormatException e) {
      throw (IOException) new IOException("Malformed number").initCause(e);
    }

    return result.toArray(new MapfileEntry[0]);
  }

  /**
   * Given map file data, create splitters given the requested granularity.
   *
   * @param grain one of the GRAIN constants defined in this class
   */
  public static PptNameAndSplitters[] make_context_splitters(MapfileEntry[] entries, int grain) {
    // Use a 2-deep map structure.  First key is an identifier
    // (~pptname) for the callee.  Second key is an identifier for the
    // caller (based on granularity).  The value is a set of Integers
    // giving the ids that are associated with that callgraph edge.
    Map<String, Map<String, Set<Long>>> callee2caller2ids = new HashMap<>();

    // For each entry
    for (int i = 0; i < entries.length; i++) {
      MapfileEntry entry = entries[i];
      String callee_ppt_name = entry.toclass() + "." + entry.tometh();

      // Compute the caller based on granularity
      String caller_condition =
          switch (grain) {
            case GRAIN_LINE ->
                "<Called from "
                    + entry.fromclass()
                    + "."
                    + entry.frommeth()
                    + ":"
                    + entry.fromline()
                    + ":"
                    + entry.fromcol()
                    + ">";
            case GRAIN_METHOD -> "<Called from " + entry.fromclass() + "." + entry.frommeth() + ">";
            case GRAIN_CLASS -> "<Called from " + entry.fromclass() + ">";
            default -> throw new UnsupportedOperationException("Unknown grain " + grain);
          };

      // Place the ID into the mapping
      Map<String, Set<Long>> caller2ids =
          callee2caller2ids.computeIfAbsent(callee_ppt_name, __ -> new LinkedHashMap<>());
      Set<Long> ids = caller2ids.computeIfAbsent(caller_condition, __ -> new TreeSet<Long>());
      ids.add(entry.id());
    } // for all entries

    ArrayList<PptNameAndSplitters> result = new ArrayList<>();

    // For each callee
    for (Map.Entry<@KeyFor("callee2caller2ids") String, Map<String, Set<Long>>> ipair :
        callee2caller2ids.entrySet()) {
      String callee_ppt_name = ipair.getKey();
      Map<String, Set<Long>> caller2ids = ipair.getValue();

      // 'splitters' collects all splitters for one callee_ppt_name
      Collection<Splitter> splitters = new ArrayList<Splitter>();

      // For each caller of that callee
      for (Map.Entry<@KeyFor("caller2ids") String, Set<Long>> jpair : caller2ids.entrySet()) {
        String caller_condition = jpair.getKey();
        List<Long> ids = new ArrayList<>(jpair.getValue());

        // Make a splitter
        long[] ids_array = new long[ids.size()];
        for (int k = 0; k < ids_array.length; k++) {
          ids_array[k] = ids.get(k).longValue();
        }

        debug.fine(
            "Creating splitter for "
                + callee_ppt_name
                + " with ids "
                + ids
                + " named "
                + caller_condition);

        Splitter splitter = new CallerContextSplitter(ids_array, caller_condition);
        splitters.add(splitter);
      }

      // Collect all splitters for one callee_ppt_name
      Splitter[] splitters_array = splitters.toArray(new Splitter[0]);
      result.add(new PptNameAndSplitters(callee_ppt_name, splitters_array));
    }

    return result.toArray(new PptNameAndSplitters[0]);
  }

  /** Simple record type to store a PptName and Splitter array. */
  public static final class PptNameAndSplitters {
    public final String ppt_name; // really more like a regexp
    public final Splitter[] splitters;

    public PptNameAndSplitters(String ppt_name, Splitter[] splitters) {
      this.ppt_name = ppt_name;
      this.splitters = splitters;
    }

    @SideEffectFree
    @Override
    public String toString(@GuardSatisfied PptNameAndSplitters this) {
      return "PptNameAndSplitters<" + ppt_name + "," + Arrays.asList(splitters).toString() + ">";
    }
  }
}
