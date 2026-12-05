package daikon.inv.unary.string.dates;

import daikon.PptSlice;
import daikon.Quant;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.SingleStringMatches;
import java.time.format.DateTimeFormatter;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.EnsuresNonNullIf;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always a date in the format DD/MM/YYYY,
 * DD-MM-YYYY, or DD.MM.YYYY. Prints as {@code x is a date in DD/MM/YYYY format (separator: /, -, or
 * .)}.
 *
 * <p>The date must exist (for example, it is not February 30), and its year must be from 1900 to
 * 2050.
 */
public class IsDateDDMMYYYY extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsDateDDMMYYYY invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** The formats of a date, such as "25/01/2019", "25-01-2019", and "25.01.2019". */
  private static final DateTimeFormatter[] FORMATS = {
    DateFormats.strictDate("dd/MM/uuuu"),
    DateFormats.strictDate("dd-MM-uuuu"),
    DateFormats.strictDate("dd.MM.uuuu")
  };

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
        // C# could use DateTime.TryParseExact; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is a date in DD/MM/YYYY format (separator: /, -, or .)";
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
   * Returns true if {@code v} is a date in DD/MM/YYYY format, as defined by {@link IsDateDDMMYYYY}.
   *
   * @param v a string
   * @return true if {@code v} is a date in DD/MM/YYYY format
   */
  @Pure
  public static boolean isValid(String v) {
    return DateFormats.isDate(v, FORMATS);
  }

  /**
   * Returns true if every non-null element of {@code seq} is a date in DD/MM/YYYY format, as
   * defined by {@link IsDateDDMMYYYY}. Null elements are ignored.
   *
   * @param seq a sequence, such as {"25/01/2019", null}; its type is {@code Object[]} so that it
   *     can be the result of {@link Quant#collectObject(Object, String)}
   * @return true if {@code seq} is non-null and every non-null element of {@code seq} is a date in
   *     DD/MM/YYYY format
   */
  @EnsuresNonNullIf(result = true, expression = "#1")
  @Pure
  public static boolean eltsAreValid(@Nullable Object @Nullable [] seq) {
    return Quant.eltsSatisfy(seq, IsDateDDMMYYYY::isValid);
  }
}
