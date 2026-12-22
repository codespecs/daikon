package daikon.split;

import daikon.Daikon;
import daikon.inv.DummyInvariant;
import java.io.File;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.nio.file.NoSuchFileException;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.MonotonicNonNull;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.checker.signature.qual.BinaryName;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import org.plumelib.reflection.ReflectionPlume;
import typequals.prototype.qual.Prototype;

/**
 * A SplitterObject is the starting point for all the information we have about a splitting
 * condition. It is created immediately when the condition is read from the {@code .spinfo} file,
 * and later contains a reference to the compiled "Splitter" object.
 */
public class SplitterObject implements Comparable<SplitterObject> {

  private @Nullable Splitter splitter;
  private String condition; // the condition
  private @BinaryName String className = "Unassigned"; // the Java classname of this Splitter
  private String directory; // the directory where it resides
  private String pptName; // the program point with which it is associated
  private boolean exists = false;
  private String testString = "Unassigned";
  // Not necessarily an error message -- really just a status message.
  private String errorMessage = "Splitter not yet loaded";
  private int guid = -999; // -999 indicates not yet set

  /** class file containing compiled code for this splitter */
  private @MonotonicNonNull File classFile;

  /**
   * The variables of each program point at which this splitter failed to compile or load. Each
   * element is the result of {@link SplitterFactory#variables} for one such program point.
   */
  private final List<Set<String>> failedVariables = new ArrayList<>();

  public boolean dummyDesired = false;
  public @Nullable String daikonFormat = null;
  public @Nullable String javaFormat = null;
  public @Nullable String escFormat = null;
  public @Nullable String simplifyFormat = null;
  public @Nullable String jmlFormat = null;
  public @Nullable String dbcFormat = null;
  public @Nullable String csharpFormat = null;

  /**
   * @param condition the splitting condition of this splitter
   * @param directory the directory where the source of this splitter is located
   */
  public SplitterObject(String pptName, String condition, String directory) {
    this.condition = condition;
    this.pptName = pptName;
    this.directory = directory;
    this.javaFormat = condition;
    this.daikonFormat = condition;
    this.csharpFormat = condition;
  }

  /**
   * Returns a Java Class corresponding to the {@code .class} file, or null.
   *
   * @param fileName the pathname of a {@code .class} file
   * @return a Java Class corresponding to the {@code .class} file, or null
   */
  static @Nullable Class<?> defineSplitterClass(@BinaryName String className, String fileName) {
    try {
      return ReflectionPlume.defineClassFromFile(className, fileName);
    } catch (FileNotFoundException | NoSuchFileException e) {
      if (!PptSplitter.dkconfig_suppressSplitterErrors) {
        System.out.println(
            "File " + fileName.substring(0, fileName.length() - 6) + ".java did not compile");
      }
      return null;
    } catch (IOException ioe) {
      System.out.println("IO Error while reading class data " + fileName);
      return null;
    } catch (UnsupportedClassVersionError ucve) { // should be more general?
      throw new Daikon.UserError(
          String.join(
              System.lineSeparator(),
              "Wrong Java version while reading file " + fileName + ": " + ucve.getMessage(),
              "This indicates a possible problem with configuration option",
              "daikon.split.SplitterFactory.compiler whose value is: "
                  + SplitterFactory.dkconfig_compiler));
    } catch (ClassFormatError cfe) {
      // For example, a class file that was truncated because its compilation was killed.
      if (!PptSplitter.dkconfig_suppressSplitterErrors) {
        System.out.println("Malformed class file " + fileName + ": " + cfe);
      }
      return null;
    }
  }

  /** Sets the "splitter" field of this object to a newly-instantiated object. */
  public void load() {
    // Clear any splitter from an earlier call, in case this call fails.
    splitter = null;
    exists = false;
    Class<?> tempClass = defineSplitterClass(className, getFullClassPath());
    if (tempClass != null) {
      Splitter newSplitter;
      try {
        newSplitter = (Splitter) tempClass.getDeclaredConstructor().newInstance();
      } catch (ReflectiveOperationException | LinkageError | RuntimeException e) {
        // LinkageError includes VerifyError and ExceptionInInitializerError.
        // RuntimeException includes ClassCastException.
        errorMessage = "Cannot instantiate " + tempClass + " for " + this.toString() + ": " + e;
        return;
      }
      splitter = newSplitter;
      DummyInvariant dummy =
          new @Prototype
          DummyInvariant(
              daikonFormat,
              javaFormat,
              escFormat,
              simplifyFormat,
              jmlFormat,
              dbcFormat,
              csharpFormat,
              dummyDesired);
      newSplitter.makeDummyInvariantFactory(dummy);
      errorMessage = "Splitter exists " + this.toString();
      exists = true;
    } else {
      errorMessage = "Cannot load the class for " + this.toString() + " from " + getFullClassPath();
    }
  }

  /**
   * Returns true if the Splitter object exists for this SplitterObject, i.e. whether it
   * successfully loaded.
   *
   * @return true if the Splitter object exists for this SplitterObject, i.e. whether it
   *     successfully loaded
   */
  public boolean splitterExists() {
    return exists;
  }

  /**
   * Returns true if the {@code .class} file exists for the Splitter represented by this
   * SplitterObject, false otherwise.
   *
   * @return true if the {@code .class} file exists for the Splitter represented by this
   *     SplitterObject, false otherwise
   */
  public boolean compiled() {
    if (classFile != null && classFile.exists()) {
      errorMessage = "Splitter exists " + this.toString();
      return true;
    }
    return false;
  }

  /**
   * Returns the Splitter that this SplitterObject represents, or null if splitterExists() == false.
   *
   * @return the Splitter that this SplitterObject represents, or null if splitterExists() == false
   */
  public @Nullable Splitter getSplitter() {
    return this.splitter;
  }

  /**
   * Records that this splitter failed to compile or load at a program point.
   *
   * @param variables the variables of the program point, as computed by {@link
   *     SplitterFactory#variables}
   */
  void recordFailure(Set<String> variables) {
    failedVariables.add(variables);
  }

  /**
   * Returns true if this splitter failed to compile or load at a program point that has all of the
   * given variables. Such a splitter is not worth retrying at a program point that has only the
   * given variables: the Java source of a splitter depends only on its condition and on the
   * variables of the program point that it is compiled against, and the given variables include
   * none that the failing program point lacked.
   *
   * @param variables the variables of a program point, as computed by {@link
   *     SplitterFactory#variables}
   * @return true if this splitter failed at a program point that has all of {@code variables}
   */
  boolean failedWithAll(Set<String> variables) {
    for (Set<String> failed : failedVariables) {
      if (failed.containsAll(variables)) {
        return true;
      }
    }
    return false;
  }

  /** Set the error message of this SplitterObject. This indicates the status of the Splitter. */
  public void setError(String errorMessage) {
    this.errorMessage = errorMessage;
  }

  /** Get the error message of this SplitterObject. */
  public String getError() {
    return this.errorMessage;
  }

  /** Set the unique ID of this splitterObject. */
  public void setGUID(int ID) {
    this.guid = ID;
  }

  /** Returns the unique ID of this splitterObject. */
  public int getGUID() {
    return this.guid;
  }

  /**
   * Returns the full source of the Splitter.
   *
   * @return the full source of the Splitter
   */
  public String getFullSourcePath() {
    return (directory + className + ".java");
  }

  /**
   * Returns the path of the class file of the Splitter.
   *
   * @return the path of the class file of the Splitter
   */
  public String getFullClassPath() {
    return (directory + className + ".class");
  }

  /**
   * Returns the program point represented by this Splitter.
   *
   * @return the program point represented by this Splitter
   */
  public String getPptName() {
    return this.pptName;
  }

  /** Set the className of this Splitter. */
  public void setClassName(@BinaryName String className) {
    this.className = className;
    classFile = new File(getFullClassPath());
  }

  /**
   * Returns the className of the Splitter.
   *
   * @return the className of the Splitter
   */
  public @BinaryName String getClassName() {
    return this.className;
  }

  public void setDirectory(String directory) {
    this.directory = directory;
  }

  public String getDirectory() {
    return this.directory;
  }

  /**
   * Returns the condition represented by the Splitter.
   *
   * @return the condition represented by the Splitter
   */
  public String condition() {
    return this.condition;
  }

  public void setTestString(String testString) {
    this.testString = testString;
  }

  public String getTestString() {
    return this.testString;
  }

  @SideEffectFree
  @Override
  public String toString(@GuardSatisfied SplitterObject this) {
    return (className
        + ": "
        + "condition: "
        + condition
        + ", testString: "
        + testString
        + ", @ "
        + pptName);
  }

  @Pure
  @Override
  public int compareTo(@GuardSatisfied SplitterObject this, SplitterObject o) {
    return this.guid - o.getGUID();
  }
}
