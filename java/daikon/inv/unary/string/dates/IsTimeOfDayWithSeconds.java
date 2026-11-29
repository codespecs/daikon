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
 * Indicates that the value of a string variable is always a time in 24-hour format, including
 * seconds. Prints as {@code x is time of day: HH:MM:SS 24-hour format with optional leading 0}.
 */
public class IsTimeOfDayWithSeconds extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsTimeOfDayWithSeconds invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** Matches a time of day in HH:MM:SS 24-hour format with optional leading 0. */
  public static final Pattern PATTERN =
      Pattern.compile("^" + H + ":" + MINUTES + ":" + SECONDS + "$");

  //
  // Required methods
  //

  /**
   * Creates a new IsTimeOfDayWithSeconds.
   *
   * @param ppt the slice with the variable of interest
   */
  private IsTimeOfDayWithSeconds(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsTimeOfDayWithSeconds. */
  private @Prototype IsTimeOfDayWithSeconds() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsTimeOfDayWithSeconds proto = new @Prototype IsTimeOfDayWithSeconds();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsTimeOfDayWithSeconds get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsTimeOfDayWithSeconds instantiate_dyn(
      @Prototype IsTimeOfDayWithSeconds this, PptSlice slice) {
    return new IsTimeOfDayWithSeconds(slice);
  }

  @Override
  protected boolean matches(String v) {
    return PATTERN.matcher(v).matches();
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsTimeOfDayWithSeconds this, OutputFormat format) {
    if (format != OutputFormat.DAIKON) {
      return format_unimplemented(format);
    }
    return var().name() + " is time of day: HH:MM:SS 24-hour format with optional leading 0";
  }
}
