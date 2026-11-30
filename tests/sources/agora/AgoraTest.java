package agora;

import java.util.ArrayList;
import java.util.LinkedList;
import java.util.List;

public class AgoraTest {

  public static void main(String[] args) {
    AgoraTest a = new AgoraTest();
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());

    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));

    // Numeric values only.
    a.stringParameter2("22");
    a.stringParameter2("122");
    a.stringParameter2("-322");
    a.stringParameter2("3.14159");
    a.stringParameter2("1.618");
    a.stringParameter2("-333333333");
    a.stringParameter2("1234567890");
    a.stringParameter2("22");
    a.stringParameter2("22");

    // Numeric values, plus one non-numeric value.
    a.stringParameter1("22");
    a.stringParameter1("122");
    a.stringParameter1("-322");
    a.stringParameter1("3.14159");
    a.stringParameter1("1.618");
    a.stringParameter1("-333333333");
    a.stringParameter1("1234567890");
    a.stringParameter1("22");
    a.stringParameter1("22");
    a.stringParameter1("");

    // URLs only.
    a.urlParameter("http://example.com");
    a.urlParameter("https://www.example.org/path?q=1");
    a.urlParameter("ftp://ftp.example.net/file.txt");
    a.urlParameter("http://93.184.216.34/");
    a.urlParameter("https://example.xn--p1ai/");
    a.urlParameter("http://[2001:db8::1]:8080/");
    a.urlParameter("http://example.com");
    a.urlParameter("https://www.example.org/path?q=1");

    // Email addresses only.
    a.emailParameter("user@example.com");
    a.emailParameter("first.last@example.org");
    a.emailParameter("a+b@sub.example.net");
    a.emailParameter("x@[192.0.2.1]");
    a.emailParameter("user@example.co.uk");
    a.emailParameter("user@example.com");
    a.emailParameter("first.last@example.org");
    a.emailParameter("a+b@sub.example.net");

    // A single numeric value.  `s.toString == "42"` makes `s.toString is numeric` redundant.
    a.oneNumericValue("42");
    a.oneNumericValue("42");
    a.oneNumericValue("42");
    a.oneNumericValue("42");
    a.oneNumericValue("42");
    a.oneNumericValue("42");

    // Arrays of numeric values, with some null elements.
    a.numericArray(new String[] {"1", "2", "3"});
    a.numericArray(new String[] {"10", "-20.5"});
    a.numericArray(new String[] {"1,000", null});
    a.numericArray(new String[] {"7", "8", "9", "10"});
    a.numericArray(new String[] {});
    a.numericArray(new String[] {"3.14159", "-1"});
    a.numericArray(new String[] {"1", "2", "3"});
    a.numericArray(new String[] {"10", "-20.5"});

    // Arrays whose elements are all null.  No format invariant is justified.
    a.nullArray(new String[] {null, null});
    a.nullArray(new String[] {null});
    a.nullArray(new String[] {});
    a.nullArray(new String[] {null, null, null});
    a.nullArray(new String[] {null, null});
    a.nullArray(new String[] {null});
  }

  void emptySequence(List<String> lst) {}

  void emptyString(String s) {}

  void stringParameter1(String s) {}

  void stringParameter2(String s) {}

  void urlParameter(String s) {}

  void emailParameter(String s) {}

  void oneNumericValue(String s) {}

  void numericArray(String[] a) {}

  void nullArray(String[] a) {}
}
