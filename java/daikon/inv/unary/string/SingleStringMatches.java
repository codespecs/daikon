package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.InvariantStatus;
import org.checkerframework.dataflow.qual.Pure;
import typequals.prototype.qual.Prototype;

/**
 * Abstract base class for invariants that state that every value of one variable of type {@code
 * String} is in some format, such as a number (for example, {@code x is numeric}). A subclass
 * defines the format by implementing {@link #matches}.
 */
public abstract class SingleStringMatches extends SingleStringFormat {
  /** UID for serialization. */
  static final long serialVersionUID = 20261128L;

  /**
   * Creates a new SingleStringMatches.
   *
   * @param ppt the slice with the variable of interest
   */
  protected SingleStringMatches(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SingleStringMatches. */
  protected @Prototype SingleStringMatches() {
    super();
  }

  /**
   * Returns true if the given string is in this invariant's format.
   *
   * @param v a string
   * @return true if {@code v} is in this invariant's format
   */
  protected abstract boolean matches(String v);

  @Override
  public InvariantStatus check_modified(String v, int count) {
    return matches(v) ? InvariantStatus.NO_CHANGE : InvariantStatus.FALSIFIED;
  }

  @Override
  public InvariantStatus add_modified(String v, int count) {
    return check_modified(v, count);
  }

  @Override
  protected double computeConfidence() {
    return 1 - Math.pow(.1, ppt.num_samples());
  }

  @Pure
  @Override
  public boolean isSameFormula(@Prototype SingleStringMatches this, Invariant other) {
    assert other.getClass() == getClass();
    return true;
  }
}
