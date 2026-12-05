package daikon.inv.unary.string.dates;

import daikon.PptSlice;
import daikon.Quant;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.SingleStringMatches;
import java.time.format.DateTimeFormatter;
import java.time.temporal.ChronoField;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.EnsuresNonNullIf;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always a time of day in 24-hour format,
 * including seconds, such as 9:05:00 or 23:59:59. The leading 0 of the hour is optional. Prints as
 * {@code x is a time of day in 24-hour HH:MM:SS format}.
 */
public class IsTimeOfDayWithSeconds extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsTimeOfDayWithSeconds invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** The format of a time of day with seconds, such as "9:05:00" or "23:59:59". */
  private static final DateTimeFormatter FORMAT =
      DateFormats.strict(DateFormats.hour(ChronoField.HOUR_OF_DAY).appendPattern(":mm:ss"));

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
    return isValid(v);
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsTimeOfDayWithSeconds this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use DateTime.TryParseExact; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is a time of day in 24-hour HH:MM:SS format";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.dates.IsTimeOfDayWithSeconds.isValid("
            + var().name_using(format)
            + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }

  /**
   * Returns true if {@code v} is a time of day with seconds, as defined by {@link
   * IsTimeOfDayWithSeconds}.
   *
   * @param v a string
   * @return true if {@code v} is a time of day with seconds
   */
  @Pure
  public static boolean isValid(String v) {
    return DateFormats.parses(v, FORMAT);
  }

  /**
   * Returns true if every non-null element of {@code seq} is a time of day with seconds, as defined
   * by {@link IsTimeOfDayWithSeconds}. Null elements are ignored.
   *
   * @param seq a sequence, such as {"9:05:00", null}; its type is {@code Object[]} so that it can
   *     be the result of {@link Quant#collectObject(Object, String)}
   * @return true if {@code seq} is non-null and every non-null element of {@code seq} is a time of
   *     day with seconds
   */
  @EnsuresNonNullIf(result = true, expression = "#1")
  @Pure
  public static boolean eltsAreValid(@Nullable Object @Nullable [] seq) {
    return Quant.eltsSatisfy(seq, IsTimeOfDayWithSeconds::isValid);
  }
}
