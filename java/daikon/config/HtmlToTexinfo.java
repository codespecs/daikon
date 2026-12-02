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
   * Matches a Javadoc {@code {@code ...}}, {@code {@literal ...}}, {@code {@link ...}}, or {@code
   * {@linkplain ...}} inline tag. Group 1 is the tag's name, such as {@code code}. Group 2 is the
   * tag's text, from which {@link #javadocHtmlToTexinfo} produces Texinfo code.
   *
   * <p>The tag's text can contain any number of brace pairs, so long as no pair is nested within
   * another. Javadoc permits nested brace pairs, but this pattern does not match a tag whose text
   * contains them. {@link #javadocHtmlToTexinfo} writes the delimiters of each tag that this
   * pattern does not match, such as {@code {@value ...}}, literally in its output.
   */
  private static final @Regex(2) Pattern javadocInlineTag =
      Pattern.compile("\\{@(code|literal|linkplain|link)\\s+([^{}]*(?:\\{[^{}]*\\}[^{}]*)*)\\}");

  /**
   * Returns {@code s}, converted from Javadoc-flavored HTML to Texinfo.
   *
   * <p>In particular, handles extra tags that may occur in Javadoc code.
   *
   * @param s Javadoc-flavored HTML
   * @return {@code s}, converted to Texinfo
   */
  public static String javadocHtmlToTexinfo(String s) {
    return javadocHtmlToTexinfo(s, false);
  }

  /**
   * Returns {@code s}, converted from Javadoc-flavored HTML to Texinfo.
   *
   * @param s Javadoc-flavored HTML
   * @param quoteAt True if this method quotes each "@" outside inline tags, so that it appears
   *     literally in the output; false if this method passes each such "@" through, so that it can
   *     start a Texinfo command such as {@code @xref}
   * @return {@code s}, converted to Texinfo
   */
  private static String javadocHtmlToTexinfo(String s, boolean quoteAt) {
    StringBuilder result = new StringBuilder();
    int pos = 0;
    Matcher m = javadocInlineTag.matcher(s);
    while (m.find(pos)) {
      result.append(textToTexinfo(s.substring(pos, m.start()), quoteAt));
      String tagText = s.substring(m.start(2), m.end(2));
      switch (s.substring(m.start(1), m.end(1))) {
        case "code" -> result.append("@code{").append(quoteTexinfo(tagText)).append("}");
        case "literal" -> result.append(quoteTexinfo(tagText));
        case "link" -> result.append("@code{").append(linkToTexinfo(tagText)).append("}");
        case "linkplain" -> result.append(linkToTexinfo(tagText));
        default -> throw new Error("Unexpected inline tag: " + s.substring(m.start(), m.end()));
      }
      pos = m.end();
    }
    result.append(textToTexinfo(s.substring(pos, s.length()), quoteAt));
    return result.toString();
  }

  /**
   * Returns {@code text}, converted from Javadoc-flavored HTML to Texinfo. {@code text} contains no
   * inline tag that {@link #javadocInlineTag} matches, and this method quotes the "@" of each
   * "{@", such as the one that starts {@code {@value ...}}, so that each other inline tag appears
   * literally in the output.
   *
   * @param text Javadoc-flavored HTML
   * @param quoteAt True if this method quotes each "@" in {@code text}; false if this method
   *     passes each "@" that does not follow "{" through, so that it can start a Texinfo command
   *     such as {@code @xref}
   * @return {@code text}, converted to Texinfo
   */
  private static String textToTexinfo(String text, boolean quoteAt) {
    if (!quoteAt) {
      text = text.replace("{@", "{@@");
    }
    return htmlToTexinfo(text, quoteAt);
  }

  /**
   * Returns, as Texinfo, the displayed text of the {@code {@link ...}} or {@code {@linkplain ...}}
   * tag whose text is {@code tagText}. That is the tag's label if it has one, and otherwise its
   * reference, without a leading "#" and with "#" written as ".". For example, the displayed text
   * of {@code {@link Foo#bar(int, int) the bar method}} is "the bar method", and the displayed text
   * of {@code {@link Foo#bar(int, int)}} is "Foo.bar(int, int)". This method converts each inline
   * tag in a label, such as {@code {@code ...}}, to Texinfo, and it quotes each "@" in a label
   * outside such tags.
   *
   * <p>For a tag without a label, this method's result can differ from the text that Javadoc
   * displays, because this method does not resolve the reference. For example, Javadoc displays
   * {@code {@link java.util.List}} as "List", not "java.util.List", and it displays {@code {@link
   * #matches}} with the method's parameter types, as in "matches(String)", not as "matches".
   *
   * @param tagText a {@code {@link ...}} or {@code {@linkplain ...}} tag's text, between the
   *     whitespace that follows the tag name and the closing brace, such as "Foo#bar(int, int) the
   *     bar method"
   * @return the displayed text of the tag, as Texinfo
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
   * Returns {@code text}, with each character that is special in Texinfo ("@", "{", and "}")
   * quoted.
   *
   * @param text a string, such as "{user@example.com}"
   * @return {@code text} with each special character quoted, such as "@{user@@example.com@}"
   */
  private static String quoteTexinfo(String text) {
    return text.replace("@", "@@").replace("{", "@{").replace("}", "@}");
  }

  /**
   * Returns {@code s}, converted from HTML to Texinfo.
   *
   * @param s HTML
   * @param quoteAt True if this method quotes each "@" in {@code s}, so that it appears literally
   *     in the output; false if this method passes each "@" through, and treats {@code @ref},
   *     {@code @xref}, and {@code @pxref} as Texinfo cross-reference commands whose braces are not
   *     quoted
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
      s = s.replaceAll("(@p?x?ref)@\\{(.*?)@\\}", "$1{$2}");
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
   * Returns {@code s}, converted from HTML to Texinfo.
   *
   * @param s HTML
   * @return {@code s}, converted to Texinfo
   */
  public static String htmlToTexinfo(String s) {
    return htmlToTexinfo(s, false);
  }
}
