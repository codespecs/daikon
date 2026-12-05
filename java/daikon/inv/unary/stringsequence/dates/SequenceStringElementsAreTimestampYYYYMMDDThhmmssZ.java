package daikon.inv.unary.stringsequence.dates;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.dates.IsTimestampYYYYMMDDThhmmssZ;
import daikon.inv.unary.stringsequence.SingleStringSequenceEltsMatch;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that all the non-null elements of an array of strings are timestamps in
 * YYYY-MM-DDTHH:MM:SS[.mmm]Z format, as defined by {@link IsTimestampYYYYMMDDThhmmssZ}. Prints as
 * {@code All the elements of x are timestamps in YYYY-MM-DDTHH:MM:SS[.mmm]Z format}.
 */
public class SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ
    extends SingleStringSequenceEltsMatch {

  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /**
   * Boolean. True iff SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ invariants should be
   * considered.
   */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Creates a new SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ.
   *
   * @param ppt the slice with the variable of interest
   */
  protected SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ. */
  protected @Prototype SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ proto =
      new @Prototype SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ get_proto() {
    return proto;
  }

  /** Returns true if this invariant is enabled. */
  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  /** Returns a new invariant over the given slice. */
  @Override
  protected SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ instantiate_dyn(
      @Prototype SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ this, PptSlice slice) {
    return new SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ(slice);
  }

  @Override
  protected boolean matches(String elt) {
    return IsTimestampYYYYMMDDThhmmssZ.isValid(elt);
  }

  @SideEffectFree
  @Override
  public String format_using(
      @GuardSatisfied SequenceStringElementsAreTimestampYYYYMMDDThhmmssZ this,
      OutputFormat format) {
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
            + " are timestamps in YYYY-MM-DDTHH:MM:SS[.mmm]Z format";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.dates.IsTimestampYYYYMMDDThhmmssZ.eltsAreValid("
            + var().name_using(format)
            + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
