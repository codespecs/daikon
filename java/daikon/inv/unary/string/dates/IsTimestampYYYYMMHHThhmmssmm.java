package daikon.inv.unary.string.dates;

import static daikon.inv.unary.string.dates.DateRegexes.*;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.SingleStringMatches;
import java.util.regex.Pattern;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always a timestamp, such as 2020-12-25T13:45:30Z
 * or 2020-02-29T00:00:00.123Z. The milliseconds are optional. Prints as {@code x is a timestamp in
 * YYYY-MM-DDTHH:MM:SS[.mmm]Z format}.
 */
public class IsTimestampYYYYMMHHThhmmssmm extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsTimestampYYYYMMHHThhmmssmm invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Matches a timestamp in the form {@code YYYY-MM-DDTHH:MM:SS.mmmZ}. Milliseconds are optional.
   */
  public static final Pattern PATTERN =
      Pattern.compile(
          "^"
              + YYYY
              + "-"
              + MONTH_NUMBER
              + "-"
              + DAY_OF_MONTH
              + "T"
              + HH
              + ":"
              + MINUTES
              + ":"
              + SECONDS
              + mmmOptional
              + "Z"
              + "$");

  //
  // Required methods
  //

  /**
   * Creates a new IsTimestampYYYYMMHHThhmmssmm.
   *
   * @param ppt the slice with the variable of interest
   */
  private IsTimestampYYYYMMHHThhmmssmm(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsTimestampYYYYMMHHThhmmssmm. */
  private @Prototype IsTimestampYYYYMMHHThhmmssmm() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsTimestampYYYYMMHHThhmmssmm proto =
      new @Prototype IsTimestampYYYYMMHHThhmmssmm();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsTimestampYYYYMMHHThhmmssmm get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsTimestampYYYYMMHHThhmmssmm instantiate_dyn(
      @Prototype IsTimestampYYYYMMHHThhmmssmm this, PptSlice slice) {
    return new IsTimestampYYYYMMHHThhmmssmm(slice);
  }

  @Override
  protected boolean matches(String v) {
    return isValid(v);
  }

  @SideEffectFree
  @Override
  public String format_using(
      @GuardSatisfied IsTimestampYYYYMMHHThhmmssmm this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch and a calendar check, as isValid does; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is a timestamp in YYYY-MM-DDTHH:MM:SS[.mmm]Z format";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.dates.IsTimestampYYYYMMHHThhmmssmm.isValid("
            + var().name_using(format)
            + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }

  /**
   * Returns true if the given string is a timestamp in the format matched by {@link #PATTERN}, and
   * its date exists in the calendar (for example, it is not February 30).
   *
   * @param v a string
   * @return true if {@code v} is a valid timestamp in this invariant's format
   */
  @Pure
  public static boolean isValid(String v) {
    if (!PATTERN.matcher(v).matches()) {
      return false;
    }
    // The value starts with YYYY-MM-DD.
    return isCalendarDate(v.substring(0, 4), v.substring(5, 7), v.substring(8, 10));
  }
}
