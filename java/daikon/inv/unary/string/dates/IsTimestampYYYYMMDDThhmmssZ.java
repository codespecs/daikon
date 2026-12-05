package daikon.inv.unary.string.dates;

import daikon.PptSlice;
import daikon.Quant;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.SingleStringMatches;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeFormatterBuilder;
import java.time.temporal.ChronoField;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.EnsuresNonNullIf;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always a timestamp, such as 2020-12-25T13:45:30Z
 * or 2020-02-29T00:00:00.123Z. The milliseconds are optional. Prints as {@code x is a timestamp in
 * YYYY-MM-DDTHH:MM:SS[.mmm]Z format}.
 *
 * <p>The date and time must exist (for example, the date is not February 30), and the year must be
 * from 1900 to 2050.
 */
public class IsTimestampYYYYMMDDThhmmssZ extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsTimestampYYYYMMDDThhmmssZ invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** The format of a timestamp, such as "2020-12-25T13:45:30Z" or "2020-02-29T00:00:00.123Z". */
  private static final DateTimeFormatter FORMAT =
      DateFormats.strict(
          new DateTimeFormatterBuilder()
              .appendValue(ChronoField.YEAR, 4)
              .appendPattern("-MM-dd'T'HH:mm:ss[.SSS]'Z'"));

  //
  // Required methods
  //

  /**
   * Creates a new IsTimestampYYYYMMDDThhmmssZ.
   *
   * @param ppt the slice with the variable of interest
   */
  private IsTimestampYYYYMMDDThhmmssZ(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsTimestampYYYYMMDDThhmmssZ. */
  private @Prototype IsTimestampYYYYMMDDThhmmssZ() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsTimestampYYYYMMDDThhmmssZ proto =
      new @Prototype IsTimestampYYYYMMDDThhmmssZ();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsTimestampYYYYMMDDThhmmssZ get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsTimestampYYYYMMDDThhmmssZ instantiate_dyn(
      @Prototype IsTimestampYYYYMMDDThhmmssZ this, PptSlice slice) {
    return new IsTimestampYYYYMMDDThhmmssZ(slice);
  }

  @Override
  protected boolean matches(String v) {
    return isValid(v);
  }

  @SideEffectFree
  @Override
  public String format_using(
      @GuardSatisfied IsTimestampYYYYMMDDThhmmssZ this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use DateTime.TryParseExact; this is not yet done.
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
        return "daikon.inv.unary.string.dates.IsTimestampYYYYMMDDThhmmssZ.isValid("
            + var().name_using(format)
            + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }

  /**
   * Returns true if {@code v} is a timestamp, as defined by {@link IsTimestampYYYYMMDDThhmmssZ}.
   *
   * @param v a string
   * @return true if {@code v} is a timestamp
   */
  @Pure
  public static boolean isValid(String v) {
    return DateFormats.isDate(v, FORMAT);
  }

  /**
   * Returns true if every non-null element of {@code seq} is a timestamp, as defined by {@link
   * IsTimestampYYYYMMDDThhmmssZ}. Null elements are ignored.
   *
   * @param seq a sequence, such as {"2020-12-25T13:45:30Z", null}; its type is {@code Object[]} so
   *     that it can be the result of {@link Quant#collectObject(Object, String)}
   * @return true if {@code seq} is non-null and every non-null element of {@code seq} is a
   *     timestamp
   */
  @EnsuresNonNullIf(result = true, expression = "#1")
  @Pure
  public static boolean eltsAreValid(@Nullable Object @Nullable [] seq) {
    return Quant.eltsSatisfy(seq, IsTimestampYYYYMMDDThhmmssZ::isValid);
  }
}
