package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.VarInfo;
import daikon.inv.*;
import daikon.inv.unary.string.dates.IsDateDDMMYYYY;
import daikon.inv.unary.string.dates.IsDateMMDDYYYY;
import java.util.List;
import java.util.Objects;
import org.checkerframework.checker.interning.qual.Interned;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import org.checkerframework.framework.qual.Unused;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable always has a fixed length n. Prints as {@code
 * LENGTH(x)==n}.
 */
public class FixedLengthString extends SingleStringFormat {

  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff FixedLengthString invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** Numerical variable specifying the string length */
  @Unused(when = Prototype.class)
  private @Nullable Integer length = null;

  //
  // Required methods
  //

  /**
   * Creates a new FixedLengthString.
   *
   * @param ppt the slice with the variable of interest
   */
  private FixedLengthString(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype FixedLengthString. */
  private @Prototype FixedLengthString() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype FixedLengthString proto = new @Prototype FixedLengthString();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype FixedLengthString get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public FixedLengthString instantiate_dyn(@Prototype FixedLengthString this, PptSlice slice) {
    return new FixedLengthString(slice);
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied FixedLengthString this, OutputFormat format) {
    switch (format) {
      case DAIKON:
        return "LENGTH(" + var().name() + ")==" + length;
      case DBCJAVA:
      case JAVA:
      case JML:
        return var().name_using(format) + ".length() == " + length;
      case CSHARPCONTRACT:
        return var().csharp_name() + ".Length == " + length;
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }

  @Override
  public InvariantStatus add_modified(@Interned String a, int count) {
    // Initialize the length the first time
    if (length == null) {
      length = a.length();
    }
    return check_modified(a, count);
  }

  @Override
  public InvariantStatus check_modified(@Interned String v, int count) {
    // This method must not change the state of the invariant.
    if (length == null) {
      return InvariantStatus.NO_CHANGE;
    }

    if (v.length() == length) {
      return InvariantStatus.NO_CHANGE;
    }
    return InvariantStatus.FALSIFIED;
  }

  @Override
  protected double computeConfidence() {
    return 1 - Math.pow(.1, ppt.num_samples());
  }

  @Pure
  @Override
  public boolean isSameFormula(Invariant other) {
    // Check type and length value
    assert other instanceof FixedLengthString;

    FixedLengthString o = (FixedLengthString) other;
    // An unknown length (null) is the same formula only as another unknown length.
    return Objects.equals(length, o.length);
  }

  /**
   * Returns true, because {@link #merge} combines invariants whose lengths differ only in that some
   * are unknown (null).
   */
  @Pure
  @Override
  public boolean mergeFormulasOk(@Prototype FixedLengthString this) {
    return true;
  }

  // This invariant does not use NI suppression.  NI suppression would create the invariant when its
  // suppressor is falsified, and the new invariant would see only the falsifying sample, not the
  // earlier samples whose lengths might differ.  Instead, isObviousDynamically() omits this
  // invariant when a date invariant that implies it holds.

  /**
   * In addition to the cases in {@link SingleStringFormat#isObviousDynamically}, a
   * FixedLengthString invariant is not reported if a fixed-length date invariant (IsDateMMDDYYYY or
   * IsDateDDMMYYYY) holds. IsDateYYYYMMDD does not imply this invariant, because it permits dates
   * both with and without separators.
   */
  @Pure
  @Override
  public @Nullable DiscardInfo isObviousDynamically(VarInfo[] vis) {
    DiscardInfo di = super.isObviousDynamically(vis);
    if (di != null) {
      return di;
    }

    VarInfo var1 = vis[0];

    PptSlice ppt_over1 = ppt.parent.findSlice(var1);
    if (ppt_over1 == null) {
      return null;
    }

    for (Invariant inv : ppt_over1.invs) {
      if (inv instanceof IsDateMMDDYYYY || inv instanceof IsDateDDMMYYYY) {
        return new DiscardInfo(
            this,
            DiscardCode.obvious,
            "FixedLengthString is implied by " + inv.getClass().getSimpleName());
      }
    }

    return null;
  }

  @SideEffectFree
  @Override
  public FixedLengthString clone(@GuardSatisfied FixedLengthString this) {
    FixedLengthString result = (FixedLengthString) super.clone();
    result.length = length;
    return result;
  }

  /**
   * Merge the invariants in invs to form a new invariant. Each must be a FixedLengthString
   * invariant. This code finds all of the FixedLengthString values from each of the invariants and
   * returns the merged invariant (if any).
   *
   * @param invs list of invariants to merge. The invariants must all be of the same type and should
   *     come from the children of parent_ppt.
   * @param parent_ppt slice that will contain the new invariant.
   */
  @Override
  public @Nullable Invariant merge(List<Invariant> invs, PptSlice parent_ppt) {

    // Create the initial parent invariant from the first child
    FixedLengthString first = (FixedLengthString) invs.get(0);
    FixedLengthString result = first.clone();
    result.ppt = parent_ppt;

    // Loop through the rest of the child invariants
    for (int i = 1; i < invs.size(); i++) {
      FixedLengthString fls = (FixedLengthString) invs.get(i);

      // If result.length is null and fls.length is not null
      if (result.length == null && fls.length != null) {
        // Set the length to the value of fls.length
        result.length = fls.length;

        // If result.length and fls.length are both not null and they have different values
      } else if (result.length != null && fls.length != null && !result.length.equals(fls.length)) {
        // Invariant falsified
        result.log("%s", "Child value with length " + fls.length + " destroyed FixedLengthString");
        return null;
      }
    }

    return result;
  }
}
