package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.VarInfo;
import daikon.inv.DiscardCode;
import daikon.inv.DiscardInfo;
import daikon.inv.Invariant;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import typequals.prototype.qual.Prototype;

/**
 * Abstract base class for invariants that state that every value of one variable of type {@code
 * String} has some property, such as a format (for example, {@code x is numeric} or {@code x is a
 * URL}).
 *
 * <p>Such an invariant is not reported for a variable that holds a type name, such as {@code
 * x.getClass().getName()}, nor when a {@link OneOfString} invariant over the same variable is
 * reported. A OneOfString invariant such as {@code x == "23"} states every value of the variable,
 * so it implies the property or makes it uninteresting.
 */
public abstract class SingleStringFormat extends SingleString {
  /** UID for serialization. */
  static final long serialVersionUID = 20261128L;

  /**
   * Creates a new SingleStringFormat.
   *
   * @param ppt the slice with the variable of interest
   */
  protected SingleStringFormat(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype SingleStringFormat. */
  protected @Prototype SingleStringFormat() {
    super();
  }

  @Pure
  @Override
  public @Nullable DiscardInfo isObviousStatically(
      @Prototype SingleStringFormat this, VarInfo[] vis) {
    if (vis[0].has_typeof()) {
      return new DiscardInfo(
          this,
          DiscardCode.obvious,
          vis[0].name()
              + " is a type name, so "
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
      // A OneOfString that is not reported does not make this invariant obvious.
      if (inv instanceof OneOfString && inv.justified() && inv.isObvious() == null) {
        return new DiscardInfo(
            this,
            DiscardCode.obvious,
            getClass().getSimpleName() + " is obvious if OneOfString is not discarded");
      }
    }

    return null;
  }
}
