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
 * Indicates that the value of a string variable is always a date in the format DD/MM/YYYY,
 * DD-MM-YYYY, or DD.MM.YYYY. Prints as {@code x is a date in DD/MM/YYYY format}.
 */
public class IsDateDDMMYYYY extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsDateDDMMYYYY invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Matches a date in DD/MM/YYYY format (Year min: 1900, Year max: 2050). For example:
   * "01/12/1900", "25.01.2019", "30-10-2050".
   */
  public static final Pattern PATTERN =
      Pattern.compile(
          ("^" + DAY_OF_MONTH + "/" + MONTH_NUMBER + "/" + YYYY2050 + "$")
              + "|"
              + ("^" + DAY_OF_MONTH + "-" + MONTH_NUMBER + "-" + YYYY2050 + "$")
              + "|"
              + ("^" + DAY_OF_MONTH + "[.]" + MONTH_NUMBER + "[.]" + YYYY2050 + "$"));

  //
  // Required methods
  //

  /**
   * Creates a new IsDateDDMMYYYY.
   *
   * @param ppt the slice with the variable of interest
   */
  private IsDateDDMMYYYY(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsDateDDMMYYYY. */
  private @Prototype IsDateDDMMYYYY() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsDateDDMMYYYY proto = new @Prototype IsDateDDMMYYYY();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsDateDDMMYYYY get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsDateDDMMYYYY instantiate_dyn(@Prototype IsDateDDMMYYYY this, PptSlice slice) {
    return new IsDateDDMMYYYY(slice);
  }

  @Override
  protected boolean matches(String v) {
    return isValid(v);
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsDateDDMMYYYY this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch and a calendar check, as isValid does; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is a date in DD/MM/YYYY format";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.dates.IsDateDDMMYYYY.isValid("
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
        && isCalendarDate(v.substring(6, 10), v.substring(3, 5), v.substring(0, 2));
  }
}
