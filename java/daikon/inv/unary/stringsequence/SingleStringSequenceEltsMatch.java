package daikon.inv.unary.stringsequence;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.InvariantStatus;
import java.util.List;
import org.checkerframework.checker.interning.qual.Interned;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import typequals.prototype.qual.NonPrototype;
import typequals.prototype.qual.Prototype;

/**
 * Abstract base class for invariants that state that every element of one variable of type {@code
 * String[]} is in some format, such as a number (for example, {@code All the elements of x are
 * numeric}). A subclass defines the format by implementing {@link #matches}.
 *
 * <p>Null elements are ignored. The invariant's confidence depends only on the samples that have a
 * non-null element, so the invariant is not reported if every element is null.
 */
public abstract class SingleStringSequenceEltsMatch extends SingleStringSequenceFormat {
  /** UID for serialization. */
  static final long serialVersionUID = 20261128L;

  /**
   * The number of samples that have had a non-null element. A sample whose array is empty or
   * contains only null elements is evidence for nothing, so it is not counted.
   */
  private int samplesWithNonNullElement = 0;

  /**
   * The most recent array that {@link #add_modified} found to be consistent with this invariant, or
   * null. Arrays are interned, so a later sample that is identical to this one need not be checked
   * again. This is only a cache, so it is not serialized.
   */
  private transient @Interned String @Nullable @Interned [] lastMatched = null;

  /** True if {@link #lastMatched} is non-null and contains a non-null element. */
  private transient boolean lastMatchedHasNonNullElement = false;

  /**
   * Creates a new SingleStringSequenceEltsMatch.
   *
   * @param ppt a slice with the variable of interest
   */
  protected SingleStringSequenceEltsMatch(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SingleStringSequenceEltsMatch. */
  protected @Prototype SingleStringSequenceEltsMatch() {
    super();
  }

  /**
   * Returns true if the given array element is in this invariant's format.
   *
   * @param elt a non-null array element
   * @return true if {@code elt} is in this invariant's format
   */
  protected abstract boolean matches(String elt);

  @Override
  public InvariantStatus check_modified(@Interned String @Interned [] a, int count) {
    for (String elt : a) {
      if (elt != null && !matches(elt)) {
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
      lastMatched = a;
      lastMatchedHasNonNullElement = hasNonNullElement(a);
    }
    if (lastMatchedHasNonNullElement) {
      samplesWithNonNullElement += count;
    }
    return InvariantStatus.NO_CHANGE;
  }

  @Override
  public InvariantStatus add_unmodified(@Interned String @Interned [] a, int count) {
    // An unmodified sample is evidence too, just as SingleStringMatches counts it via
    // ppt.num_samples().  Usually `a` is lastMatched, so add_modified does not re-check it.
    return add_modified(a, count);
  }

  @Override
  protected double computeConfidence() {
    // This also covers the cases of no samples and of arrays that are always empty.
    if (samplesWithNonNullElement == 0) {
      return CONFIDENCE_UNJUSTIFIED;
    }
    return 1 - Math.pow(.1, samplesWithNonNullElement);
  }

  @Pure
  @Override
  public boolean isSameFormula(@Prototype SingleStringSequenceEltsMatch this, Invariant other) {
    assert other.getClass() == getClass();
    return true;
  }

  /**
   * Returns the invariant formed by merging the given invariants. The result's count of samples
   * with a non-null element is the sum of the given invariants' counts.
   *
   * @param invs a list of invariants to merge. The invariants must all be of the same type and
   *     should come from the children of parent_ppt.
   * @param parent_ppt the slice that will contain the new invariant
   * @return the merged invariant
   */
  @Override
  public @Nullable @NonPrototype SingleStringSequenceEltsMatch merge(
      @Prototype SingleStringSequenceEltsMatch this,
      List<@NonPrototype Invariant> invs,
      PptSlice parent_ppt) {
    SingleStringSequenceEltsMatch result =
        (SingleStringSequenceEltsMatch) super.merge(invs, parent_ppt);
    if (result == null) {
      return null;
    }
    result.samplesWithNonNullElement = 0;
    for (Invariant inv : invs) {
      result.samplesWithNonNullElement +=
          ((SingleStringSequenceEltsMatch) inv).samplesWithNonNullElement;
    }
    return result;
  }
}
