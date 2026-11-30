package daikon.inv.unary.stringsequence.dates;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.dates.IsTimestampYYYYMMHHThhmmssmm;
import daikon.inv.unary.stringsequence.SingleStringSequenceEltsMatch;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that all the non-null elements of an array of strings are timestamps in
 * YYYY-MM-DDTHH:MM:SS[.mmm]Z format, as defined by {@link IsTimestampYYYYMMHHThhmmssmm}. Prints as
 * {@code All the elements of x are timestamps in YYYY-MM-DDTHH:MM:SS[.mmm]Z format}.
 */
public class SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm
    extends SingleStringSequenceEltsMatch {

  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /**
   * Boolean. True iff SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm invariants should be
   * considered.
   */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Creates a new SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm.
   *
   * @param ppt the slice with the variable of interest
   */
  protected SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm. */
  protected @Prototype SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm proto =
      new @Prototype SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm get_proto() {
    return proto;
  }

  /** Returns true if this invariant is enabled. */
  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  /** Returns a new invariant over the given slice. */
  @Override
  protected SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm instantiate_dyn(
      @Prototype SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm this, PptSlice slice) {
    return new SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm(slice);
  }

  @Override
  protected boolean matches(String elt) {
    return IsTimestampYYYYMMHHThhmmssmm.isValid(elt);
  }

  @SideEffectFree
  @Override
  public String format_using(
      @GuardSatisfied SequenceStringElementsAreTimestampYYYYMMHHThhmmssmm this,
      OutputFormat format) {
    if (format != OutputFormat.DAIKON) {
      return format_unimplemented(format);
    }
    return "All the elements of "
        + var().name()
        + " are timestamps in YYYY-MM-DDTHH:MM:SS[.mmm]Z format";
  }
}
