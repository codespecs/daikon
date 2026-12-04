package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.Quant;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import java.math.BigDecimal;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.EnsuresNonNullIf;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always a decimal number, such as {@code
 * -1,234.5} or {@code 6.02e23}. Prints as {@code x is numeric}.
 *
 * <p>A string is numeric if {@link BigDecimal#BigDecimal(String)} accepts it, after removal of the
 * commas that separate groups of digits in its integer part. That is, a number has an optional
 * sign, an integer part, an optional fractional part, and an optional exponent, as in {@code
 * +1.5E-3}. It has at least one digit, before or after the decimal point, as in {@code 5.} and
 * {@code .5}, and it can have leading zeros, as in {@code 007}. If its integer part contains a
 * comma, then the commas must separate the integer part into groups of three digits, except that
 * the first group can have one or two digits, as in {@code 1,234,567}. A digit is any character for
 * which {@link Character#isDigit(char)} is true. The following strings are not numeric: {@code
 * NaN}, {@code Infinity}, {@code 0x1F}, a string that contains whitespace, and a string such as
 * {@code 1e9999999999} whose exponent is too large for {@code BigDecimal}.
 */
public class IsNumeric extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsNumeric invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  //
  // Required methods
  //

  /**
   * Creates a new IsNumeric.
   *
   * @param ppt a slice with the variable of interest
   */
  private IsNumeric(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsNumeric. */
  private @Prototype IsNumeric() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsNumeric proto = new @Prototype IsNumeric();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsNumeric get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsNumeric instantiate_dyn(@Prototype IsNumeric this, PptSlice slice) {
    return new IsNumeric(slice);
  }

  @Override
  protected boolean matches(String v) {
    return isNumeric(v);
  }

  /**
   * Returns true if {@code s} is numeric, as defined by {@link IsNumeric}.
   *
   * @param s a string, such as "-1,234.5"
   * @return true if {@code s} is numeric
   */
  @Pure
  public static boolean isNumeric(String s) {
    if (s.indexOf(',') != -1) {
      String withoutCommas = removeGroupingCommas(s);
      if (withoutCommas == null) {
        return false;
      }
      s = withoutCommas;
    }
    try {
      new BigDecimal(s);
      return true;
    } catch (NumberFormatException e) {
      return false;
    }
  }

  /**
   * Returns {@code s} without the commas that separate groups of digits in its integer part.
   *
   * @param s a string, such as "-1,234.5"
   * @return {@code s} without commas, such as "-1234.5", or null if a comma in {@code s} is not
   *     between digits of its integer part, or if the commas do not separate the integer part into
   *     groups of three digits (except that the first group can have one or two digits)
   */
  @Pure
  private static @Nullable String removeGroupingCommas(String s) {
    int start = (s.startsWith("+") || s.startsWith("-")) ? 1 : 0;
    int end = start;
    while (end < s.length() && (Character.isDigit(s.charAt(end)) || s.charAt(end) == ',')) {
      end++;
    }
    if (s.indexOf(',', end) != -1) {
      return null;
    }
    String[] groups = s.substring(start, end).split(",", -1);
    if (groups[0].isEmpty() || groups[0].length() > 3) {
      return null;
    }
    for (int i = 1; i < groups.length; i++) {
      if (groups[i].length() != 3) {
        return null;
      }
    }
    return s.substring(0, start) + String.join("", groups) + s.substring(end);
  }

  /**
   * Returns true if every non-null element of {@code seq} is a numeric string, as defined by {@link
   * IsNumeric}. Null elements are ignored.
   *
   * @param seq a sequence, such as {"1", null, "-2.5"}; its type is {@code Object[]} so that it can
   *     be the result of {@link Quant#collectObject(Object, String)}
   * @return true if {@code seq} is non-null and every non-null element of {@code seq} is a numeric
   *     string
   */
  @EnsuresNonNullIf(result = true, expression = "#1")
  @Pure
  public static boolean eltsAreNumeric(@Nullable Object @Nullable [] seq) {
    return Quant.eltsSatisfy(seq, IsNumeric::isNumeric);
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsNumeric this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is numeric";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.IsNumeric.isNumeric(" + var().name_using(format) + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
