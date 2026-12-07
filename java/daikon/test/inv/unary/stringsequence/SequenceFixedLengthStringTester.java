package daikon.test.inv.unary.stringsequence;

import static java.util.logging.Level.INFO;
import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import daikon.Daikon;
import daikon.DynamicConstants;
import daikon.PptSlice;
import daikon.PptTopLevel;
import daikon.ProglangType;
import daikon.ValueTuple;
import daikon.VarComparabilityNone;
import daikon.VarInfo;
import daikon.VarInfoAux;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import daikon.inv.unary.stringsequence.SequenceFixedLengthString;
import daikon.test.Common;
import org.junit.After;
import org.junit.Before;
import org.junit.BeforeClass;
import org.junit.Test;
import org.plumelib.util.Intern;

/** Tests the confidence of {@link SequenceFixedLengthString}. */
@SuppressWarnings("nullness") // test code
public class SequenceFixedLengthStringTester {

  /**
   * The value of {@link DynamicConstants#dkconfig_use_dynamic_constant_optimization} before the
   * test.
   */
  private boolean oldUseDynamicConstantOptimization;

  /** Sets up logging. */
  @BeforeClass
  public static void setUpClass() {
    daikon.LogHelper.setupLogs(INFO);
  }

  /**
   * Sets up the prototype invariants, and turns off the dynamic constant optimization, which would
   * delay the instantiation of invariants.
   */
  @Before
  public void setUp() {
    // Do not depend on global state that earlier tests leave behind.
    Daikon.cleanup();
    Daikon.setup_proto_invs();
    Daikon.setup_NISuppression();
    oldUseDynamicConstantOptimization = DynamicConstants.dkconfig_use_dynamic_constant_optimization;
    DynamicConstants.dkconfig_use_dynamic_constant_optimization = false;
  }

  /** Restores the dynamic constant optimization, which {@link #setUp} turned off. */
  @After
  public void tearDown() {
    DynamicConstants.dkconfig_use_dynamic_constant_optimization = oldUseDynamicConstantOptimization;
  }

  /**
   * Returns the SequenceFixedLengthString invariant that Daikon infers over a {@code String[]}
   * variable from {@code samples}.
   *
   * @param samples the values of the variable, one per sample
   * @return the SequenceFixedLengthString invariant over the variable
   */
  @SuppressWarnings("interning") // newly-created VarInfo; interning of string literals
  private static SequenceFixedLengthString infer(String[]... samples) {
    VarInfo a =
        new VarInfo(
            "a[]",
            ProglangType.STRING_ARRAY,
            ProglangType.STRING_ARRAY,
            VarComparabilityNone.it,
            VarInfoAux.getDefault());
    PptTopLevel ppt =
        Common.makePptTopLevel("Foo.bar(java.lang.String[]):::ENTER", new VarInfo[] {a});
    ppt.createEqualityView();
    for (String[] sample : samples) {
      ValueTuple vt =
          new ValueTuple(new Object[] {Intern.intern(sample)}, new int[] {ValueTuple.MODIFIED});
      ppt.add_bottom_up(vt, 1);
    }
    PptSlice slice = ppt.findSlice(a);
    if (slice == null) {
      fail("no slice over " + a.name());
    }
    for (Invariant inv : slice.invs) {
      if (inv instanceof SequenceFixedLengthString sfls) {
        return sfls;
      }
    }
    fail("no SequenceFixedLengthString invariant over " + a.name());
    throw new Error("unreachable");
  }

  /** Each sample whose array has a non-null element is evidence for the invariant. */
  @Test
  public void testNonNullElementsAreEvidence() {
    SequenceFixedLengthString inv =
        infer(new String[] {"ab"}, new String[] {"cd", "ef"}, new String[] {"gh"});
    assertEquals("All the elements of a[] have LENGTH=2", inv.format_using(OutputFormat.DAIKON));
    assertTrue(inv.justified());
  }

  /** A sample whose array is empty is not evidence for the invariant. */
  @Test
  public void testEmptyArraysAreNotEvidence() {
    SequenceFixedLengthString inv = infer(new String[] {"ab"}, new String[] {}, new String[] {});
    assertFalse(inv.justified());
  }

  /** A sample whose array contains only null elements is not evidence for the invariant. */
  @Test
  public void testNullElementsAreNotEvidence() {
    SequenceFixedLengthString inv =
        infer(new String[] {"ab"}, new String[] {null}, new String[] {null, null});
    assertFalse(inv.justified());
  }
}
