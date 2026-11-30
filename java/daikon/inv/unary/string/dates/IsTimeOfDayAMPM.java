package daikon.inv.unary.string.dates;

import static daikon.inv.unary.string.dates.DateRegexes.*;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.SingleStringMatches;
import java.util.regex.Pattern;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always a time of day in 12-hour format, such as
 * 1:30 PM or 12:00am. The leading 0 of the hour is optional, and AM or PM is required. Prints as
 * {@code x is a time of day in 12-hour HH:MM AM/PM format}.
 */
public class IsTimeOfDayAMPM extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsTimeOfDayAMPM invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Matches a time of day in 12-hour format, with optional leading 0 and with trailing AM or PM.
   */
  public static final Pattern PATTERN = Pattern.compile("^" + H12 + ":" + MINUTES + AMPM + "$");

  //
  // Required methods
  //

  /**
   * Creates a new IsTimeOfDayAMPM.
   *
   * @param ppt the slice with the variable of interest
   */
  private IsTimeOfDayAMPM(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsTimeOfDayAMPM. */
  private @Prototype IsTimeOfDayAMPM() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsTimeOfDayAMPM proto = new @Prototype IsTimeOfDayAMPM();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsTimeOfDayAMPM get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsTimeOfDayAMPM instantiate_dyn(@Prototype IsTimeOfDayAMPM this, PptSlice slice) {
    return new IsTimeOfDayAMPM(slice);
  }

  @Override
  protected boolean matches(String v) {
    return PATTERN.matcher(v).matches();
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsTimeOfDayAMPM this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch with the same regular expression; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is a time of day in 12-hour HH:MM AM/PM format";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.dates.IsTimeOfDayAMPM.PATTERN.matcher("
            + var().name_using(format)
            + ").matches()";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
