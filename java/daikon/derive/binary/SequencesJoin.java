package daikon.derive.binary;

import daikon.*;
import daikon.derive.*;
import java.lang.reflect.Array;
import java.util.logging.Level;
import java.util.logging.Logger;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import org.plumelib.util.Intern;

/**
 * Derived variable representing the "join" of two sequences. That is, if the two sequences came
 * from the same original data structure (like an array of multi-field objects) then we join the two
 * sequences and generate a hashcode of the join value. This allows us to detect uniqueness and
 * equality style invariants across the data structure rather than just one slice of it. Works for
 * number and string arrays.
 *
 * <p>Each join element holds a 32-bit code for each of its two elements, so two distinct elements
 * can have the same code, as the strings "Aa" and "BB" do. Then two distinct pairs can produce
 * equal join elements, and Daikon can fail to report an invariant, such as that the join contains
 * no duplicates.
 */
public final class SequencesJoin extends BinaryDerivation {
  static final long serialVersionUID = 20020122L;

  /** Debug tracer. */
  public static final Logger debug = Logger.getLogger("daikon.derive.binary.SequencesJoin");

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff SequencesJoin derived variables should be generated. */
  public static boolean dkconfig_enabled = false;

  @Override
  public VarInfo var1(@GuardSatisfied SequencesJoin this) {
    return base1;
  }

  @Override
  public VarInfo var2(@GuardSatisfied SequencesJoin this) {
    return base2;
  }

  /**
   * Create a new SequencesJoin derivation.
   *
   * @param vi1 the first of the two variables this is based on
   * @param vi2 the second of the two variables this is based on
   */
  SequencesJoin(VarInfo vi1, VarInfo vi2) {
    super(vi1, vi2);
  }

  /**
   * Returns a new sequence of hashcodes that is the join of the hashcodes of the component
   * sequences. This is modified whenever either component sequence is modified.
   *
   * @param full_vt the value tuple of a program point to compute the derived value from
   */
  @Override
  public ValueAndModified computeValueAndModifiedImpl(ValueTuple full_vt) {
    Object val1 = var1().getValue(full_vt);
    Object val2 = var2().getValue(full_vt);

    // Each value is null or an array, such as a long[], a double[], or a String[].
    int length1 = (val1 == null) ? 0 : Array.getLength(val1);
    int length2 = (val2 == null) ? 0 : Array.getLength(val2);

    assert length1 == length2;

    long[] result = new long[length1];

    // In a hashcode[] value, a null reference is stored as 0, which is indistinguishable from a
    // numeric 0.  Whether a 0 element is null therefore depends on the file rep type of the base.
    boolean isHashcode1 = var1().file_rep_type.baseIsHashcode();
    boolean isHashcode2 = var2().file_rep_type.baseIsHashcode();

    for (int i = 0; i < length1; i++) {
      Object e1 = element(val1, i, isHashcode1);
      Object e2 = element(val2, i, isHashcode2);
      // The high 32 bits hold the code of e1, and the low 32 bits hold the code of e2.  Daikon
      // reads a hashcode of 0 as null, and a join element is 0 only if both elements are null.
      result[i] = ((long) elementCode(e1) << 32) | (elementCode(e2) & 0xFFFFFFFFL);
    }

    int mod = ValueTuple.UNMODIFIED;
    int mod1 = var1().getModified(full_vt);
    int mod2 = var2().getModified(full_vt);

    if (mod1 == ValueTuple.MODIFIED) {
      mod = ValueTuple.MODIFIED;
    }
    if (mod2 == ValueTuple.MODIFIED) {
      mod = ValueTuple.MODIFIED;
    }
    if (mod1 == ValueTuple.MISSING_NONSENSICAL) {
      mod = ValueTuple.MISSING_NONSENSICAL;
    }
    if (mod2 == ValueTuple.MISSING_NONSENSICAL) {
      mod = ValueTuple.MISSING_NONSENSICAL;
    }
    /*
     * v1\v2  Unm  Mod  Mis
     *
     * Unm    Unm  Mod  Mis
     * Mod    Mod  Mod  Mis
     * Mis    Mis  Mis  Mis
     */

    return new ValueAndModified(Intern.intern(result), mod);
  }

  /**
   * Returns element {@code i} of {@code array}, or null if the element represents a null reference.
   *
   * @param array null, or an array such as a long[], a double[], or a String[]
   * @param i an index into {@code array}
   * @param isHashcode true if {@code array} is the value of a hashcode[] variable, in which a null
   *     reference is stored as 0
   * @return element {@code i} of {@code array}, boxed if it is primitive, or null if it represents
   *     a null reference
   */
  private static @Nullable Object element(@Nullable Object array, int i, boolean isHashcode) {
    if (array == null) {
      return null;
    }
    if (isHashcode && ((long[]) array)[i] == 0) {
      return null;
    }
    // Array.get boxes a primitive element, as in a long[], into a wrapper such as a Long.
    return Array.get(array, i);
  }

  /**
   * An arbitrary constant that {@link #elementCode} combines with the hash code of each non-null
   * element. Common values such as 0, 0.0, and "" have hash code 0, which is the code of null; the
   * constant makes their codes differ from the code of null.
   */
  private static final int HASH_MASK = 0x9E3779B9;

  /**
   * Returns a 32-bit code for {@code element}, an element of a sequence. The code is 0 if {@code
   * element} is null, and otherwise it is the {@link #elementHash} of {@code element}, XORed with
   * {@link #HASH_MASK}, or 1 if that would be 0. Thus the code of a non-null element is never 0.
   * Two distinct elements can have the same code.
   *
   * @param element an element of a sequence, such as a Long, a Double, or a String, or null
   * @return a 32-bit code for {@code element}, which is 0 iff {@code element} is null
   */
  private static int elementCode(@Nullable Object element) {
    if (element == null) {
      return 0;
    }
    int code = elementHash(element) ^ HASH_MASK;
    return (code == 0) ? 1 : code;
  }

  /**
   * Returns a 32-bit hash of {@code element}. Distinct Longs in the range of an int have distinct
   * hashes, and the Doubles 0.0 and -0.0 have the same hash, because {@code 0.0 == -0.0}.
   *
   * @param element an element of a sequence, such as a Long, a Double, or a String
   * @return a 32-bit hash of {@code element}
   */
  private static int elementHash(Object element) {
    if (element instanceof Long) {
      long value = (Long) element;
      // Long.hashCode(value) would be the same for -1 and 0, for -2 and 1, and so on.
      return (value == (int) value) ? (int) value : Long.hashCode(value);
    }
    if (element instanceof Double) {
      double value = (Double) element;
      // Adding 0.0 converts -0.0 to 0.0 and leaves every other value unchanged.
      return Double.hashCode(value + 0.0);
    }
    return element.hashCode();
  }

  @Override
  protected VarInfo makeVarInfo() {
    VarInfo var1 = var1();
    VarInfo var2 = var2();

    VarInfo vi = VarInfo.make_function("join", var1, var2);

    // Set the declared type and file rep types
    String newTypeName = "Join(" + var1.type.toString() + "," + var2.type.toString() + ")";
    vi.type = ProglangType.parse(newTypeName + "[]");
    if (debug.isLoggable(Level.FINE)) {
      debug.fine("New decl type is " + vi.type.toString());
    }
    vi.file_rep_type = ProglangType.HASHCODE_ARRAY;
    // make_function copied the rep type of var1, which might differ from the type of the result.
    vi.rep_type = vi.file_rep_type.fileTypeToRepType();

    // Generate a new comparability based on base comparabilities' indices
    vi.comparability =
        VarComparability.makeComparabilitySameIndices(newTypeName, var1.comparability);

    return vi;
  }

  @SideEffectFree
  @Override
  public String toString(@GuardSatisfied SequencesJoin this) {
    return "[SequencesJoin of " + var1().name() + " " + var2().name() + "]";
  }

  @Pure
  @Override
  public boolean isSameFormula(Derivation other) {
    return (other instanceof SequencesJoin);
  }

  @SideEffectFree
  @Override
  public String esc_name(String index) {
    return String.format("join[%s,%s]", var1().esc_name(), var2().esc_name());
  }
}
