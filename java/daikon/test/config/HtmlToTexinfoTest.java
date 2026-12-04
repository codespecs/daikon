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
    // An "@" that does not start a cross-reference appears literally.
    testHtmlToTexinfoHelper("mail user@example.com", "mail user@@example.com");
    testHtmlToTexinfoHelper("annotated @Nullable", "annotated @@Nullable");
    testHtmlToTexinfoHelper("@xref{A} and @pxref{B}.", "@xref{A} and @pxref{B}.");
    // Braces within a cross-reference's argument do not end the cross-reference.
    testHtmlToTexinfoHelper(
        "@xref{Node,,Set {x}, other-manual}.", "@xref{Node,,Set @{x@}, other-manual}.");
    testHtmlToTexinfoHelper("@xref{A {x}} and @ref{B}, {y}.", "@xref{A @{x@}} and @ref{B}, @{y@}.");
    testHtmlToTexinfoHelper("@xref{A, @pxref{B}}", "@xref{A, @pxref{B}}");
    testHtmlToTexinfoHelper("@xref{A {x}", "@xref@{A @{x@}");
    // Only @ref, @xref, and @pxref are cross-reference commands.
    testHtmlToTexinfoHelper("@ref{A}", "@ref{A}");
    testHtmlToTexinfoHelper("@pref{A}", "@@pref@{A@}");
    testHtmlToTexinfoHelper("@xxref{A}", "@@xxref@{A@}");
    // HTML formatting within a cross-reference's argument.
    testHtmlToTexinfoHelper(
        "@xref{Node,,the <code>Foo</code> class}.", "@xref{Node,,the @code{Foo} class}.");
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
    testJavadocHtmlToTexinfoHelper("@xref{A} and @ref{B}.", "@xref{A} and @ref{B}.");
    testJavadocHtmlToTexinfoHelper("@pref{A}", "@@pref@{A@}");
    // An inline tag within a cross-reference's argument.
    testJavadocHtmlToTexinfoHelper(
        "@xref{Node,,the {@link Foo} class}.", "@xref{Node,,the @code{Foo} class}.");
    testJavadocHtmlToTexinfoHelper(
        "@xref{Node,,the {@code {x}} set}.", "@xref{Node,,the @code{@{x@}} set}.");
    testJavadocHtmlToTexinfoHelper(
        "@xref{Node,,see {@literal @xref{A}}}.", "@xref{Node,,see @@xref@{A@}}.");
    testJavadocHtmlToTexinfoHelper(
        "@xref{Node,,{@link Foo @pxref{A}}}.", "@xref{Node,,@code{@@pxref@{A@}}}.");
    testJavadocHtmlToTexinfoHelper("@xref{A {@code b}", "@xref@{A @code{b}");
    // Any other "@" outside inline tags appears literally.
    testJavadocHtmlToTexinfoHelper("mail user@example.com", "mail user@@example.com");
    testJavadocHtmlToTexinfoHelper("see {@value #X}.", "see @{@@value #X@}.");
    testJavadocHtmlToTexinfoHelper("see {@code a", "see @{@@code a");
    // An inline tag nested within an unconverted inline tag also appears literally.
    testJavadocHtmlToTexinfoHelper(
        "{@summary Uses {@code X}} and {@code Y}.",
        "@{@@summary Uses @{@@code X@}@} and @code{Y}.");
    testJavadocHtmlToTexinfoHelper(
        "{@inheritDoc} and {@code Y}.", "@{@@inheritDoc@} and @code{Y}.");
    // An unclosed, unconverted inline tag does not prevent converting later inline tags.
    testJavadocHtmlToTexinfoHelper("{@summary Uses {@code X}", "@{@@summary Uses @code{X}");
    testJavadocHtmlToTexinfoHelper(
        "@xref{Node,,see {@value #X}}.", "@xref{Node,,see @{@@value #X@}}.");
    // Braces within a cross-reference's argument remain quoted.
    testJavadocHtmlToTexinfoHelper("@xref{A,,a {b} c}", "@xref{A,,a @{b@} c}");
    // {@linkplain ...} and {@literal ...}, which are not in code font.
    testJavadocHtmlToTexinfoHelper("see {@linkplain Foo the foo}.", "see the foo.");
    testJavadocHtmlToTexinfoHelper("see {@linkplain Foo#bar}.", "see Foo.bar.");
    testJavadocHtmlToTexinfoHelper("so {@literal a<b @c{d}}.", "so a<b @@c@{d@}.");
    // Nested braces.
    testJavadocHtmlToTexinfoHelper("see {@link Foo {@code a{b}}}.", "see @code{@code{a@{b@}}}.");
    testJavadocHtmlToTexinfoHelper("such as {@code {{a}}}.", "such as @code{@{@{a@}@}}.");
    testJavadocHtmlToTexinfoHelper(
        "see {@link Foo the {@code a{b}} c}.", "see @code{the @code{a@{b@}} c}.");
    // Line breaks.
    testJavadocHtmlToTexinfoHelper(
        "see {@link Foo#bar(int," + lineSep + "     int)}.", "see @code{Foo.bar(int, int)}.");
    testJavadocHtmlToTexinfoHelper(
        "such as {@code a," + lineSep + " b}.", "such as @code{a," + lineSep + "b}.");
  }

  private void testJavadocHtmlToTexinfoHelper(String in, String expected) {
    String actual = HtmlToTexinfo.javadocHtmlToTexinfo(in);
    assertEquals(expected, actual);
  }
}
