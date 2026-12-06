package daikon.inv.unary.stringsequence;

import daikon.PptSlice;
import daikon.VarInfo;
import daikon.inv.*;
import daikon.inv.unary.stringsequence.dates.SequenceStringElementsAreDateDDMMYYYY;
import daikon.inv.unary.stringsequence.dates.SequenceStringElementsAreDateMMDDYYYY;
import java.util.List;
import java.util.Objects;
import org.checkerframework.checker.interning.qual.Interned;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.MonotonicNonNull;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import org.checkerframework.framework.qual.Unused;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that all the elements of an array of strings have a fixed length n. Prints as {@code
 * All the elements of x have LENGTH=n}.
 */
public class SequenceFixedLengthString extends SingleStringSequenceFormat {

  /** UID for serialization. */
  static final long serialVersionUID = 20220423L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. true iff SequenceFixedLengthString invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** Numerical variable specifying the length of the array string elements */
  @Unused(when = Prototype.class)
  private @MonotonicNonNull Integer elements_length = null;

  /**
   * The number of samples that have had a non-null element. A sample whose array is empty or
   * contains only null elements is evidence for nothing, so it is not counted.
   */
  private int samplesWithNonNullElement = 0;

  /**
   * The most recent array that {@link #add_modified} found to be consistent with this invariant, or
   * null. Arrays are interned, and {@link #elements_length} never changes once set, so a later
   * sample that is identical to this one need not be checked again. This is only a cache, so it is
   * not serialized.
   */
  private transient @Interned String @Nullable @Interned [] lastMatched = null;

  /** True if {@link #lastMatched} is non-null and contains a non-null element. */
  private transient boolean lastMatchedHasNonNullElement = false;

  /**
   * Creates a new SequenceFixedLengthString.
   *
   * @param ppt a slice with the variable of interest
   */
  protected SequenceFixedLengthString(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SequenceFixedLengthString. */
  protected @Prototype SequenceFixedLengthString() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype SequenceFixedLengthString proto =
      new @Prototype SequenceFixedLengthString();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype SequenceFixedLengthString get_proto() {
    return proto;
  }

  /** Returns true if this invariant is enabled. */
  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  /** Returns a new invariant over the given slice. */
  @Override
  protected SequenceFixedLengthString instantiate_dyn(
      @Prototype SequenceFixedLengthString this, PptSlice slice) {
    return new SequenceFixedLengthString(slice);
  }

  @Override
  public String repr(@GuardSatisfied SequenceFixedLengthString this) {
    return "SequenceFixedLengthString " + varNames() + ": length=" + elements_length;
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied SequenceFixedLengthString this, OutputFormat format) {
    return switch (format) {
      case DAIKON -> "All the elements of " + var().name() + " have LENGTH=" + elements_length;
      case DBCJAVA, JAVA, JML ->
          "daikon.Quant.eltsHaveLength(" + var().name_using(format) + ", " + elements_length + ")";
      case CSHARPCONTRACT -> {
        String[] split = var().csharp_array_split();
        yield "Contract.ForAll("
            + split[0]
            + ", x => x"
            + split[1]
            + " == null || x"
            + split[1]
            + ".Length == "
            + elements_length
            + ")";
      }
      // ESC/Java and Simplify cannot reason about string contents.
      case ESCJAVA, SIMPLIFY -> format_unimplemented(format);
    };
  }

  /**
   * Returns the length of the first non-null element of the array, or null if there is none.
   *
   * @param a an array of strings
   * @return the length of the first non-null element of {@code a}, or null if there is none
   */
  private static @Nullable Integer firstNonNullLength(@Interned String @Interned [] a) {
    if (a == null) {
      return null;
    }
    for (String elt : a) {
      if (elt != null) {
        return elt.length();
      }
    }
    return null;
  }

  /**
   * Returns {@link InvariantStatus#FALSIFIED} if {@code a} has a non-null element whose length
   * differs from this invariant's length, or, if this invariant has no length yet, if two non-null
   * elements of {@code a} have different lengths. Otherwise returns {@link
   * InvariantStatus#NO_CHANGE}. Does not change the state of this invariant.
   */
  @Override
  public InvariantStatus check_modified(@Interned String @Interned [] a, int count) {

    if (a == null || a.length == 0) {
      return InvariantStatus.NO_CHANGE;
    }

    Integer expected_length = (elements_length != null) ? elements_length : firstNonNullLength(a);
    if (expected_length == null) {
      // All elements are null.
      return InvariantStatus.NO_CHANGE;
    }

    for (int i = 0; i < a.length; i++) {
      // If the array element is not null and its length is different to expected_length, the
      // invariant is falsified
      if (a[i] != null && a[i].length() != expected_length) {
        return InvariantStatus.FALSIFIED;
      }
    }

    return InvariantStatus.NO_CHANGE;
  }

  @Override
  public InvariantStatus add_modified(@Interned String @Interned [] a, int count) {
    if (a != lastMatched) {
      if (check_modified(a, count) == InvariantStatus.FALSIFIED) {
        return InvariantStatus.FALSIFIED;
      }
      Integer len = firstNonNullLength(a);
      // Initialize elements_length the first time a non-null element is seen
      if (len != null && elements_length == null) {
        elements_length = len;
      }
      lastMatched = a;
      lastMatchedHasNonNullElement = (len != null);
    }
    if (lastMatchedHasNonNullElement) {
      samplesWithNonNullElement += count;
    }
    return InvariantStatus.NO_CHANGE;
  }

  @Override
  public InvariantStatus add_unmodified(@Interned String @Interned [] a, int count) {
    // An unmodified sample is evidence too, just as FixedLengthString counts it via
    // ppt.num_samples().  Usually `a` is lastMatched, so add_modified does not re-check it.
    return add_modified(a, count);
  }

  @Override
  protected double computeConfidence() {
    // This also covers the cases of no samples, of arrays that are always empty, and of an unknown
    // length.
    if (samplesWithNonNullElement == 0) {
      return CONFIDENCE_UNJUSTIFIED;
    }
    return 1 - Math.pow(.1, samplesWithNonNullElement);
  }

  @Pure
  @Override
  public boolean isSameFormula(Invariant other) {
    assert other instanceof SequenceFixedLengthString;
    SequenceFixedLengthString o = (SequenceFixedLengthString) other;
    // An unknown length (null) is the same formula only as another unknown length.
    return Objects.equals(elements_length, o.elements_length);
  }

  /**
   * Returns true, because {@link #merge} combines invariants whose lengths differ only in that some
   * are unknown (null).
   */
  @Pure
  @Override
  public boolean mergeFormulasOk(@Prototype SequenceFixedLengthString this) {
    return true;
  }

  // This invariant does not use NI suppression.  NI suppression would create the invariant when its
  // suppressor is falsified, and the new invariant would see only the falsifying sample, not the
  // earlier samples whose element lengths might differ.  Instead, isObviousDynamically() omits this
  // invariant when a date invariant that implies it holds.

  /**
   * In addition to the cases in {@link SingleStringSequenceFormat#isObviousDynamically}, a
   * SequenceFixedLengthString invariant is not reported if a fixed-length date invariant
   * (SequenceStringElementsAreDateMMDDYYYY or SequenceStringElementsAreDateDDMMYYYY) holds.
   * SequenceStringElementsAreDateYYYYMMDD does not imply this invariant, because it permits dates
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
      if (inv instanceof SequenceStringElementsAreDateMMDDYYYY
          || inv instanceof SequenceStringElementsAreDateDDMMYYYY) {
        return new DiscardInfo(
            this,
            DiscardCode.obvious,
            "SequenceFixedLengthString is implied by " + inv.getClass().getSimpleName());
      }
    }

    return null;
  }

  /**
   * Returns the invariant formed by merging {@code invs}, or null if two of them have different
   * lengths. The result's count of samples with a non-null element is the sum of the counts of
   * {@code invs}.
   *
   * @param invs a list of SequenceFixedLengthString invariants to merge; they should come from the
   *     children of parent_ppt
   * @param parent_ppt the slice that will contain the new invariant
   * @return the merged invariant, or null if two of {@code invs} have different lengths
   */
  @Override
  public @Nullable Invariant merge(List<Invariant> invs, PptSlice parent_ppt) {
    // Create the initial parent invariant from the first child
    SequenceFixedLengthString first = (SequenceFixedLengthString) invs.get(0);
    SequenceFixedLengthString result = (SequenceFixedLengthString) first.clone();
    result.ppt = parent_ppt;

    // Loop through the rest of the child invariants
    for (int i = 1; i < invs.size(); i++) {
      SequenceFixedLengthString sfls = (SequenceFixedLengthString) invs.get(i);

      // If result.elements_length is null and sfls.elements_length is not null
      if (result.elements_length == null && sfls.elements_length != null) {
        // Set the elements_length to the value of sfls.elements_length
        result.elements_length = sfls.elements_length;
      } else if (result.elements_length != null
          && sfls.elements_length != null
          && !result.elements_length.equals(sfls.elements_length)) {
        // Invariant falsified
        result.log(
            "%s",
            "Child value with elements_length "
                + sfls.elements_length
                + " destroyed SequenceFixedLengthString");
        return null;
      }
      result.samplesWithNonNullElement += sfls.samplesWithNonNullElement;
    }
    return result;
  }
}
