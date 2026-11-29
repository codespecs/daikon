package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import java.util.regex.Pattern;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the string variable always represents a number. Prints as {@code x is Numeric}.
 */
public class IsNumeric extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  /**
   * Matches positive and negative decimal numbers with optional fractional part (decimal places).
   * Permits "," every three digits. Forbids leading zero except before a decimal point. Forbids
   * trailing "." without any fractional digits. Forbids leading "." without any whole-number
   * digits.
   */
  public static final Pattern PATTERN =
      Pattern.compile(
          "^"
              // Optional plus or minus sign
              + "[-+]?"
              // Whole part of the number
              + "(0|([1-9](\\d*|\\d{0,2}(,\\d{3})*)))"
              // Fractional part of the number
              + "(\\.\\d+)?"
              + "$");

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
   * @param ppt the slice with the variable of interest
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
    return PATTERN.matcher(v).matches();
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsNumeric this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch with the same regular expression; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is Numeric";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.IsNumeric.PATTERN.matcher("
            + var().name_using(format)
            + ").matches()";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
