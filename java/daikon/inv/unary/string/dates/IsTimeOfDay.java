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
 * Indicates that the value of a string variable is always a time of day in 24-hour format, such as
 * 9:05 or 23:59. The leading 0 of the hour is optional. Prints as {@code x is a time of day in
 * 24-hour HH:MM format}.
 */
public class IsTimeOfDay extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsTimeOfDay invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** Matches a time of day in HH:MM 24-hour format, with optional leading 0. */
  public static final Pattern PATTERN = Pattern.compile("^" + H + ":" + MINUTES + "$");

  //
  // Required methods
  //

  /**
   * Creates a new IsTimeOfDay.
   *
   * @param ppt the slice with the variable of interest
   */
  private IsTimeOfDay(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsTimeOfDay. */
  private @Prototype IsTimeOfDay() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsTimeOfDay proto = new @Prototype IsTimeOfDay();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsTimeOfDay get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsTimeOfDay instantiate_dyn(@Prototype IsTimeOfDay this, PptSlice slice) {
    return new IsTimeOfDay(slice);
  }

  @Override
  protected boolean matches(String v) {
    return PATTERN.matcher(v).matches();
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsTimeOfDay this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch with the same regular expression; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is a time of day in 24-hour HH:MM format";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.dates.IsTimeOfDay.PATTERN.matcher("
            + var().name_using(format)
            + ").matches()";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
