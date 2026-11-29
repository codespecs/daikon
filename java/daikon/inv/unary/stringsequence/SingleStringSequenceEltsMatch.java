package daikon.inv.unary.stringsequence;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.InvariantStatus;
import daikon.inv.ValueSet.ValueSetStringArray;
import java.util.List;
import org.checkerframework.checker.interning.qual.Interned;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import typequals.prototype.qual.NonPrototype;
import typequals.prototype.qual.Prototype;

/**
 * Abstract base class for invariants that state that every element of one variable of type {@code
 * String[]} is in some format, such as a number (for example, {@code All the elements of x are
 * Numeric}). A subclass defines the format by implementing {@link #matches}.
 *
 * <p>Null elements are ignored. The invariant is not reported if every element is null.
 */
public abstract class SingleStringSequenceEltsMatch extends SingleStringSequenceFormat {
  /** UID for serialization. */
  static final long serialVersionUID = 20261128L;

  /**
   * True if every element of every sample is null. Without this field, the invariant would be
   * reported for a variable whose arrays contain only null elements.
   */
  private boolean allElementsAreNull = true;

  /**
   * Creates a new SingleStringSequenceEltsMatch.
   *
   * @param ppt the slice with the variable of interest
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
    InvariantStatus status = check_modified(a, count);
    if (status != InvariantStatus.FALSIFIED && hasNonNullElement(a)) {
      allElementsAreNull = false;
    }
    return status;
  }

  @Override
  protected double computeConfidence() {
    // If there are no samples over the variable, the invariant is unjustified.
    if (ppt.num_samples() == 0) {
      return CONFIDENCE_UNJUSTIFIED;
    }

    // If the array never has any elements, the invariant is unjustified.
    ValueSetStringArray vs = (ValueSetStringArray) var().get_value_set();
    if (vs.elem_cnt() == 0) {
      return CONFIDENCE_UNJUSTIFIED;
    }

    if (allElementsAreNull) {
      return CONFIDENCE_UNJUSTIFIED;
    }

    return 1 - Math.pow(.1, ppt.num_samples());
  }

  @Pure
  @Override
  public boolean isSameFormula(@Prototype SingleStringSequenceEltsMatch this, Invariant other) {
    assert other.getClass() == getClass();
    return true;
  }

  /**
   * Returns the invariant formed by merging the given invariants. The result has seen a non-null
   * element if any of the given invariants has.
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
    for (Invariant inv : invs) {
      if (!((SingleStringSequenceEltsMatch) inv).allElementsAreNull) {
        result.allElementsAreNull = false;
        break;
      }
    }
    return result;
  }
}
