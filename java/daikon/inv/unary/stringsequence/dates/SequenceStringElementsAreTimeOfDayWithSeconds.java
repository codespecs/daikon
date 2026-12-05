package daikon.inv.unary.stringsequence.dates;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.dates.IsTimeOfDayWithSeconds;
import daikon.inv.unary.stringsequence.SingleStringSequenceEltsMatch;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that all the non-null elements of an array of strings are times of day in 24-hour
 * HH:MM:SS format, as defined by {@link IsTimeOfDayWithSeconds}. Prints as {@code All the elements
 * of x are times of day in 24-hour HH:MM:SS format}.
 */
public class SequenceStringElementsAreTimeOfDayWithSeconds extends SingleStringSequenceEltsMatch {

  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /**
   * Boolean. True iff SequenceStringElementsAreTimeOfDayWithSeconds invariants should be
   * considered.
   */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Creates a new SequenceStringElementsAreTimeOfDayWithSeconds.
   *
   * @param ppt the slice with the variable of interest
   */
  protected SequenceStringElementsAreTimeOfDayWithSeconds(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SequenceStringElementsAreTimeOfDayWithSeconds. */
  protected @Prototype SequenceStringElementsAreTimeOfDayWithSeconds() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype SequenceStringElementsAreTimeOfDayWithSeconds proto =
      new @Prototype SequenceStringElementsAreTimeOfDayWithSeconds();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype SequenceStringElementsAreTimeOfDayWithSeconds get_proto() {
    return proto;
  }

  /** Returns true if this invariant is enabled. */
  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  /** Returns a new invariant over the given slice. */
  @Override
  protected SequenceStringElementsAreTimeOfDayWithSeconds instantiate_dyn(
      @Prototype SequenceStringElementsAreTimeOfDayWithSeconds this, PptSlice slice) {
    return new SequenceStringElementsAreTimeOfDayWithSeconds(slice);
  }

  @Override
  protected boolean matches(String elt) {
    return IsTimeOfDayWithSeconds.isValid(elt);
  }

  @SideEffectFree
  @Override
  public String format_using(
      @GuardSatisfied SequenceStringElementsAreTimeOfDayWithSeconds this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use DateTime.TryParseExact; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return "All the elements of "
            + var().name()
            + " are times of day in 24-hour HH:MM:SS format";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.dates.IsTimeOfDayWithSeconds.eltsAreValid("
            + var().name_using(format)
            + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
