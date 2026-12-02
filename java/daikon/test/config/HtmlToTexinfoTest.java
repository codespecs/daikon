package daikon.test.config;

import static org.junit.Assert.assertEquals;

import daikon.config.*;
import junit.framework.*;
import org.junit.Test;

public class HtmlToTexinfoTest {

  private static final String lineSep = System.lineSeparator();

  @Test
  public void testHtmlToTexinfo() {
    testHtmlToTexinfoHelper("some &lt;text&gt; &amp; I like {it}", "some <text> & I like @{it@}");
    testHtmlToTexinfoHelper(
        "The <tt>--conf_limit</tt> command-line option to Daikon",
        "The @code{--conf_limit} command-line option to Daikon");
    testHtmlToTexinfoHelper(
        "The <code>--conf_limit</code> command-line option to Daikon",
        "The @code{--conf_limit} command-line option to Daikon");
  }

  private void testHtmlToTexinfoHelper(String in, String expected) {
    String actual = HtmlToTexinfo.htmlToTexinfo(in);
    assertEquals(expected, actual);
  }

  @Test
  public void testJavadocHtmlToTexinfo() {
    // Same as for testHtmlToTexinfo
    testJavadocHtmlToTexinfoHelper(
        "some &lt;text&gt; &amp; I like {it}", "some <text> & I like @{it@}");
    testJavadocHtmlToTexinfoHelper(
        "The <tt>--conf_limit</tt> command-line option to Daikon",
        "The @code{--conf_limit} command-line option to Daikon");
    testJavadocHtmlToTexinfoHelper(
        "The <code>--conf_limit</code> command-line option to Daikon",
        "The @code{--conf_limit} command-line option to Daikon");

    // Additional test cases
    testJavadocHtmlToTexinfoHelper(
        "Split bi-implications {@code a <==> b} into two separate implications {@code a ==> b} and"
            + " {@code b ==> a})",
        "Split bi-implications @code{a <==> b} into two separate implications @code{a ==> b} and"
            + " @code{b ==> a})");
    testJavadocHtmlToTexinfoHelper(
        "     * {@code {e1, e2, e3, ...} subset of x[]}.",
        "     * @code{@{e1, e2, e3, ...@} subset of x[]}.");
    testJavadocHtmlToTexinfoHelper("as defined by {@link IsUrl}.", "as defined by @code{IsUrl}.");
    testJavadocHtmlToTexinfoHelper("see {@link #matches}.", "see @code{matches}.");
    testJavadocHtmlToTexinfoHelper(
        "see {@link Foo#bar(int, int)}.", "see @code{Foo.bar(int, int)}.");
    testJavadocHtmlToTexinfoHelper(
        "see {@link Foo#bar(int, int) the bar method}.", "see @code{the bar method}.");
    testJavadocHtmlToTexinfoHelper(
        "see {@link Foo the {@code bar} method}.", "see @code{the @code{bar} method}.");
    testJavadocHtmlToTexinfoHelper(
        "see {@link Foo {@code a} and {@code b}}.", "see @code{@code{a} and @code{b}}.");
    testJavadocHtmlToTexinfoHelper(
        "write to {@link Foo user@example.com}.", "write to @code{user@@example.com}.");
    testJavadocHtmlToTexinfoHelper(
        "such as {@code user@[1.2.3.4]}.", "such as @code{user@@[1.2.3.4]}.");
    testJavadocHtmlToTexinfoHelper(
        "see {@link Foo#bar(@Nullable)}.", "see @code{Foo.bar(@@Nullable)}.");
    testJavadocHtmlToTexinfoHelper("see {@link Foo @xref{Bar}}.", "see @code{@@xref@{Bar@}}.");
    // Outside inline tags, a cross-reference is passed through as a Texinfo command.
    testJavadocHtmlToTexinfoHelper("see @xref{Bar}.", "see @xref{Bar}.");
    testJavadocHtmlToTexinfoHelper("a @xref{A} and {b}.", "a @xref{A} and @{b@}.");
    testJavadocHtmlToTexinfoHelper(
        "see {@linkplain Foo#bar(int, int) the bar method}.", "see the bar method.");
    testJavadocHtmlToTexinfoHelper("see {@linkplain Foo#bar(int, int)}.", "see Foo.bar(int, int).");
    testJavadocHtmlToTexinfoHelper("such as {@literal {a@b}}.", "such as @{a@@b@}.");
    // An inline tag that is not converted appears literally.
    testJavadocHtmlToTexinfoHelper("at most {@value #MAX}.", "at most @{@@value #MAX@}.");
    testJavadocHtmlToTexinfoHelper(
        "see {@link Foo the {@code a{b}} c}.", "see @{@@link Foo the @code{a@{b@}} c@}.");
    // Outside inline tags, each "@" that does not start a cross-reference appears literally.
    testJavadocHtmlToTexinfoHelper("elements that are @NonNull.", "elements that are @@NonNull.");
    testJavadocHtmlToTexinfoHelper("write to user@example.com.", "write to user@@example.com.");
    // A cross-reference can span lines.
    testJavadocHtmlToTexinfoHelper(
        "see @xref{Some" + lineSep + "Node}.", "see @xref{Some" + lineSep + "Node}.");
    // Leading spaces are removed from continuation lines within inline tags, too.
    testJavadocHtmlToTexinfoHelper(
        "such as {@literal a" + lineSep + " b}.", "such as a" + lineSep + "b.");
    testJavadocHtmlToTexinfoHelper(
        "such as {@code a" + lineSep + " b}.", "such as @code{a" + lineSep + "b}.");
    // An unbalanced ")" does not prevent whitespace from ending the reference.
    testJavadocHtmlToTexinfoHelper("see {@link Foo) see #x}.", "see @code{see #x}.");
  }

  private void testJavadocHtmlToTexinfoHelper(String in, String expected) {
    String actual = HtmlToTexinfo.javadocHtmlToTexinfo(in);
    assertEquals(expected, actual);
  }
}
