package daikon.inv.unary.stringsequence;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.string.IsEmail;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that all elements of an array of strings are email addresses, as defined by {@link
 * IsEmail}. Prints as {@code All the elements of x are email addresses}.
 */
public class SequenceStringElementsAreEmail extends SingleStringSequenceEltsMatch {

  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff SequenceStringElementsAreEmail invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Creates a new SequenceStringElementsAreEmail.
   *
   * @param ppt the slice with the variable of interest
   */
  protected SequenceStringElementsAreEmail(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SequenceStringElementsAreEmail. */
  protected @Prototype SequenceStringElementsAreEmail() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype SequenceStringElementsAreEmail proto =
      new @Prototype SequenceStringElementsAreEmail();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype SequenceStringElementsAreEmail get_proto() {
    return proto;
  }

  /** Returns true if this invariant is enabled. */
  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  /** Returns a new invariant over the given slice. */
  @Override
  protected SequenceStringElementsAreEmail instantiate_dyn(
      @Prototype SequenceStringElementsAreEmail this, PptSlice slice) {
    return new SequenceStringElementsAreEmail(slice);
  }

  @Override
  protected boolean matches(String elt) {
    return IsEmail.PATTERN.matcher(elt).matches();
  }

  @SideEffectFree
  @Override
  public String format_using(
      @GuardSatisfied SequenceStringElementsAreEmail this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch with the same regular expression; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return "All the elements of " + var().name() + " are email addresses";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.Quant.eltsMatch("
            + var().name_using(format)
            + ", daikon.inv.unary.string.IsEmail.PATTERN)";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
