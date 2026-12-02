package daikon.config;

import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.checkerframework.checker.regex.qual.Regex;

/** Supplies a static method htmlToTexinfo that converts HTML to Texinfo format. */
public class HtmlToTexinfo {

  /** Do not instantiate. */
  private HtmlToTexinfo() {
    throw new UnsupportedOperationException("Do not instantiate");
  }

  private static final String lineSep = System.lineSeparator();

  /**
   * Matches a Javadoc {@code {@code ...}} or {@code {@link ...}} inline tag. Group 1 is the tag's
   * name, {@code code} or {@code link}. Group 2 is the tag's text, from which {@link
   * #javadocHtmlToTexinfo} produces Texinfo code.
   */
  public static @Regex(2) Pattern javadocInlineTag;

  static {
    // Matches a tag whose text contains any number of brace pairs, so long as no pair is nested
    // within another.  Javadoc permits nested brace pairs, but this regex does not match a tag
    // that contains them; such a tag appears literally in the output.
    javadocInlineTag = Pattern.compile("\\{@(code|link)\\s+([^{}]*(?:\\{[^{}]*\\}[^{}]*)*)\\}");
  }

  /**
   * Converts Javadoc-flavored HTML to Texinfo.
   *
   * <p>In particular, handles extra tags that may occur in Javadoc code.
   */
  public static String javadocHtmlToTexinfo(String s) {
    return javadocHtmlToTexinfo(s, false);
  }

  /**
   * Converts Javadoc-flavored HTML to Texinfo.
   *
   * @param s Javadoc-flavored HTML
   * @param quoteAt if true, quote each "@" outside inline tags, so that it appears literally in the
   *     output. If false, pass each such "@" through, so that it can start a Texinfo command such
   *     as {@code @xref}.
   * @return {@code s}, converted to Texinfo
   */
  private static String javadocHtmlToTexinfo(String s, boolean quoteAt) {
    StringBuilder result = new StringBuilder();
    int pos = 0;
    Matcher m = javadocInlineTag.matcher(s);
    while (m.find(pos)) {
      result.append(htmlToTexinfo(s.substring(pos, m.start()), quoteAt));
      String tagText = s.substring(m.start(2), m.end(2));
      result.append("@code{");
      if (s.substring(m.start(1), m.end(1)).equals("link")) {
        result.append(linkToTexinfo(tagText));
      } else {
        result.append(quoteTexinfo(tagText));
      }
      result.append("}");
      pos = m.end();
    }
    result.append(htmlToTexinfo(s.substring(pos, s.length()), quoteAt));
    return result.toString();
  }

  /**
   * Returns, as Texinfo, the text that Javadoc displays for the given {@code {@link ...}} tag. That
   * is the tag's label if it has one, and otherwise its reference, without a leading "#" and with
   * "#" written as ".". For example, the text of {@code {@link Foo#bar(int, int) the bar method}}
   * is "the bar method", and the text of {@code {@link Foo#bar(int, int)}} is "Foo.bar(int, int)".
   * A label can contain inline tags such as {@code {@code ...}}, which are converted to Texinfo.
   * Each "@" in a label, outside such tags, is quoted.
   *
   * @param tagText a {@code {@link ...}} tag's text, between the whitespace that follows the tag
   *     name and the closing brace, such as "Foo#bar(int, int) the bar method"
   * @return the text that Javadoc displays for the tag, as Texinfo
   */
  private static String linkToTexinfo(String tagText) {
    // The reference ends at the first whitespace that is not within parentheses or angle brackets.
    int refEnd = 0;
    int parenDepth = 0;
    int angleDepth = 0;
    while (refEnd < tagText.length()) {
      char c = tagText.charAt(refEnd);
      if (c == '(') {
        parenDepth++;
      } else if (c == ')') {
        parenDepth--;
      } else if (c == '<') {
        angleDepth++;
      } else if (c == '>') {
        angleDepth--;
      } else if (parenDepth == 0 && angleDepth == 0 && Character.isWhitespace(c)) {
        break;
      }
      refEnd++;
    }
    String label = tagText.substring(refEnd).trim();
    if (!label.isEmpty()) {
      return javadocHtmlToTexinfo(label, true);
    }
    String ref = tagText.substring(0, refEnd);
    if (ref.startsWith("#")) {
      ref = ref.substring(1);
    }
    return quoteTexinfo(ref.replace('#', '.'));
  }

  /**
   * Returns the given text, with each character that is special in Texinfo ("@", "{", and "}")
   * quoted.
   *
   * @param text a string, such as "{user@example.com}"
   * @return {@code text} with each special character quoted, such as "@{user@@example.com@}"
   */
  private static String quoteTexinfo(String text) {
    return text.replace("@", "@@").replace("{", "@{").replace("}", "@}");
  }

  /**
   * Converts HTML to Texinfo.
   *
   * @param s HTML
   * @param quoteAt if true, quote each "@" in {@code s}, so that it appears literally in the
   *     output. If false, pass each "@" through, and treat {@code @ref}, {@code @xref}, and
   *     {@code @pxref} as Texinfo cross-reference commands whose braces are not quoted.
   * @return {@code s}, converted to Texinfo
   */
  private static String htmlToTexinfo(String s, boolean quoteAt) {

    if (quoteAt) {
      s = s.replace("@", "@@");
    }

    // Remove leading spaces, which throw off Info.
    s = s.replace(lineSep + " ", lineSep);

    s = s.replace("{", "@{");
    s = s.replace("}", "@}");
    if (!quoteAt) {
      s = s.replaceAll("(@p?x?ref)@\\{(.*)@\\}", "$1{$2}");
    }
    s = s.replace("<br>", "@*");
    s = s.replace(lineSep + lineSep + "<p>", lineSep + lineSep);
    s = s.replace("<p>", "@*@*");
    // Sadly, Javadoc prohibits the <samp> tag.  Use <code> instead.
    s = s.replace("<samp>", "@samp{");
    s = s.replace("</samp>", "}");
    s = s.replace("<code>", "@code{");
    s = s.replace("</code>", "}");
    s = s.replace(lineSep + "<pre>" + lineSep, lineSep + "@example" + lineSep);
    s = s.replace("<pre>" + lineSep, lineSep + "@example" + lineSep);
    s = s.replace(lineSep + "<pre>", lineSep + "@example" + lineSep);
    s = s.replace("<pre>", lineSep + "@example" + lineSep);
    s = s.replace(lineSep + "</pre>" + lineSep, lineSep + "@end example" + lineSep);
    s = s.replace("</pre>" + lineSep, lineSep + "@end example" + lineSep);
    s = s.replace(lineSep + "</pre>", lineSep + "@end example" + lineSep);
    s = s.replace("</pre>", lineSep + "@end example" + lineSep);
    // Catch-all for parameters, filenames, etc. for which there is no specific HTML formatting.
    // But Javadoc should use {@code ...} rather than <tt>.
    s = s.replace("<tt>", "@code{");
    s = s.replace("</tt>", "}");

    // Other HTML formatting to handle in the future
    // BLOCKQUOTE, "\n\n",        ""
    // LI,         "\n@item ",    ""
    // UL,         "\n\n@itemize @bullet\n", "\n@end itemize\n"
    // OL,         "\n\n@itemize @bullet\n", "\n@end itemize\n"
    // MENU,       "\n\n@itemize @bullet\n", "\n@end itemize\n"
    // DIR,        "\n\n@itemize @bullet\n", "\n@end itemize\n"
    // H1,         "\n\n@section ",  "\n"
    // H2,         "\n\n@section ",  "\n"
    // H3,         "\n\n@section ",  "\n"
    // H4,         "\n\n@section ",  "\n"
    // A,          "", ""
    // SUP,        "^", ""

    s = s.replace("&gt;", ">");
    s = s.replace("&ge;", ">=");
    s = s.replace("&lt;", "<");
    s = s.replace("&le;", "<=");
    s = s.replace("&rArr;", "->");

    // &amp must come last
    s = s.replace("&amp;", "&");

    return s;
  }

  /**
   * Converts HTML to Texinfo.
   *
   * @param s HTML
   * @return {@code s}, converted to Texinfo
   */
  public static String htmlToTexinfo(String s) {
    return htmlToTexinfo(s, false);
  }
}
