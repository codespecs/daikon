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
 * Indicates that the value of a string variable is always a date in the format MM/DD/YYYY,
 * MM-DD-YYYY, or MM.DD.YYYY. Prints as {@code x is a date in MM/DD/YYYY format}.
 */
public class IsDateMMDDYYYY extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsDateMMDDYYYY invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Matches a date in MM/DD/YYYY format (Year min: 1900, Year max: 2050). For example:
   * "12/01/1900", "01.25.2019", "10-30-2050".
   */
  public static final Pattern PATTERN =
      Pattern.compile(
          ("^" + MONTH_NUMBER + "/" + DAY_OF_MONTH + "/" + YYYY2050 + "$")
              + "|"
              + ("^" + MONTH_NUMBER + "-" + DAY_OF_MONTH + "-" + YYYY2050 + "$")
              + "|"
              + ("^" + MONTH_NUMBER + "[.]" + DAY_OF_MONTH + "[.]" + YYYY2050 + "$"));

  //
  // Required methods
  //

  /**
   * Creates a new IsDateMMDDYYYY.
   *
   * @param ppt the slice with the variable of interest
   */
  private IsDateMMDDYYYY(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsDateMMDDYYYY. */
  private @Prototype IsDateMMDDYYYY() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsDateMMDDYYYY proto = new @Prototype IsDateMMDDYYYY();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsDateMMDDYYYY get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsDateMMDDYYYY instantiate_dyn(@Prototype IsDateMMDDYYYY this, PptSlice slice) {
    return new IsDateMMDDYYYY(slice);
  }

  @Override
  protected boolean matches(String v) {
    return isValid(v);
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsDateMMDDYYYY this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch and a calendar check, as isValid does; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is a date in MM/DD/YYYY format";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.dates.IsDateMMDDYYYY.isValid("
            + var().name_using(format)
            + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }

  /**
   * Returns true if the given string is a date in the format matched by {@link #PATTERN}, and the
   * date exists in the calendar (for example, it is not February 30).
   *
   * @param v a string
   * @return true if {@code v} is a valid date in this invariant's format
   */
  @Pure
  public static boolean isValid(String v) {
    return PATTERN.matcher(v).matches()
        && isCalendarDate(v.substring(6, 10), v.substring(0, 2), v.substring(3, 5));
  }
}
