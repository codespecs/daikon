package daikon.inv.unary.stringsequence;

import daikon.PptSlice;
import daikon.VarInfo;
import daikon.inv.DiscardCode;
import daikon.inv.DiscardInfo;
import daikon.inv.Invariant;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import typequals.prototype.qual.Prototype;

/**
 * Abstract base class for invariants that state that every element of one variable of type {@code
 * String[]} has some property, such as a format (for example, {@code All the elements of x are
 * Numeric}) or a length (for example, {@code All the elements of x have LENGTH=5}).
 *
 * <p>Such an invariant is not reported for a variable that holds type names, such as {@code
 * x[].getClass().getName()}, nor when an {@link EltOneOfString} or {@link OneOfStringSequence}
 * invariant holds over the same variable. An EltOneOfString invariant such as {@code x[] elements
 * == "23"}, or a OneOfStringSequence invariant such as {@code x[] == ["10", "20", "30", "40"]},
 * states every value of the elements, so it implies the property or makes it uninteresting.
 */
public abstract class SingleStringSequenceFormat extends SingleStringSequence {
  /** UID for serialization. */
  static final long serialVersionUID = 20261128L;

  /**
   * Creates a new SingleStringSequenceFormat.
   *
   * @param ppt the slice with the variable of interest
   */
  protected SingleStringSequenceFormat(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SingleStringSequenceFormat. */
  protected @Prototype SingleStringSequenceFormat() {
    super();
  }

  @Pure
  @Override
  public @Nullable DiscardInfo isObviousStatically(
      @Prototype SingleStringSequenceFormat this, VarInfo[] vis) {
    if (vis[0].has_typeof()) {
      return new DiscardInfo(
          this,
          DiscardCode.obvious,
          vis[0].name()
              + " holds type names, so "
              + getClass().getSimpleName()
              + " is uninteresting");
    }
    return super.isObviousStatically(vis);
  }

  @Pure
  @Override
  public @Nullable DiscardInfo isObviousDynamically(VarInfo[] vis) {
    DiscardInfo di = super.isObviousDynamically(vis);
    if (di != null) {
      return di;
    }

    PptSlice ppt_over1 = ppt.parent.findSlice(vis[0]);
    if (ppt_over1 == null) {
      return null;
    }

    for (Invariant inv : ppt_over1.invs) {
      if (inv instanceof EltOneOfString || inv instanceof OneOfStringSequence) {
        return new DiscardInfo(
            this,
            DiscardCode.obvious,
            getClass().getSimpleName()
                + " is obvious if "
                + inv.getClass().getSimpleName()
                + " is not discarded");
      }
    }

    return null;
  }
}
