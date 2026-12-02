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
   * Matches the start of a Javadoc {@code {@code ...}}, {@code {@link ...}}, {@code {@linkplain
   * ...}}, or {@code {@literal ...}} inline tag, through the whitespace that follows the tag's
   * name. Group 1 is the tag's name, such as "code".
   */
  private static final @Regex(1) Pattern javadocInlineTagStart =
      Pattern.compile("\\{@(code|link|linkplain|literal)\\s+");

  /**
   * Matches an "@" that does not start a Texinfo cross-reference, that is, an "@" that is not
   * followed by "ref{", "xref{", or "pxref{".
   */
  private static final Pattern atNotStartingXref = Pattern.compile("@(?!p?x?ref\\{)");

  /**
   * Matches a Texinfo cross-reference command, such as "@xref", whose braces {@link #htmlToTexinfo}
   * has quoted, as in "@xref@{Node name@}". Group 1 is the command, and group 2 is its argument.
   */
  private static final @Regex(2) Pattern quotedXref = Pattern.compile("(@p?x?ref)@\\{(.*?)@\\}");

  /**
   * Returns {@code s}, converted from Javadoc-flavored HTML to Texinfo.
   *
   * <p>In particular, handles extra tags that may occur in Javadoc code.
   *
   * @param s a string of Javadoc-flavored HTML
   * @return {@code s}, converted to Texinfo
   */
  public static String javadocHtmlToTexinfo(String s) {
    return javadocHtmlToTexinfo(removeLeadingSpaces(s), false);
  }

  /**
   * Returns {@code s}, converted from Javadoc-flavored HTML to Texinfo. This method does not remove
   * leading spaces; see {@link #removeLeadingSpaces}.
   *
   * <p>This method converts each {@code {@code ...}}, {@code {@link ...}}, {@code {@linkplain
   * ...}}, and {@code {@literal ...}} inline tag. Its output shows any other inline tag, such as
   * {@code {@value ...}}, literally.
   *
   * @param s a string of Javadoc-flavored HTML
   * @param quoteAt True if this method quotes each "@" outside inline tags, so that it appears
   *     literally in the output; false if this method quotes each such "@" except one that starts a
   *     Texinfo cross-reference command such as {@code @xref}, which this method passes through
   * @return {@code s}, converted to Texinfo
   */
  private static String javadocHtmlToTexinfo(String s, boolean quoteAt) {
    StringBuilder result = new StringBuilder();
    int pos = 0;
    Matcher m = javadocInlineTagStart.matcher(s);
    while (m.find(pos)) {
      int tagEnd = closingBraceIndex(s, m.start());
      if (tagEnd == -1) {
        // The tag has no closing brace.  Treat the rest of s as text.
        break;
      }
      result.append(htmlToTexinfo(s.substring(pos, m.start()), quoteAt));
      String tagName = s.substring(m.start(1), m.end(1));
      String tagText = s.substring(m.end(), tagEnd);
      switch (tagName) {
        case "code":
          result.append("@code{").append(quoteTexinfo(tagText)).append("}");
          break;
        case "literal":
          result.append(quoteTexinfo(tagText));
          break;
        case "link":
          result.append("@code{").append(linkToTexinfo(tagText)).append("}");
          break;
        case "linkplain":
          result.append(linkToTexinfo(tagText));
          break;
        default:
          throw new Error("Unexpected inline tag name: " + tagName);
      }
      pos = tagEnd + 1;
    }
    result.append(htmlToTexinfo(s.substring(pos, s.length()), quoteAt));
    return result.toString();
  }

  /**
   * Returns the index of the "}" that matches the "{" at index {@code openIndex} of {@code s}, or
   * -1 if {@code s} has no such "}".
   *
   * @param s a string
   * @param openIndex the index of a "{" in {@code s}
   * @return the index of the "}" that matches the "{" at {@code openIndex}, or -1 if there is none
   */
  private static int closingBraceIndex(String s, int openIndex) {
    int depth = 0;
    for (int i = openIndex; i < s.length(); i++) {
      char c = s.charAt(i);
      if (c == '{') {
        depth++;
      } else if (c == '}') {
        depth--;
        if (depth == 0) {
          return i;
        }
      }
    }
    return -1;
  }

  /**
   * Returns {@code s}, with the first space after each line separator removed. Leading spaces throw
   * off Info.
   *
   * @param s a string
   * @return {@code s}, with the first space after each line separator removed
   */
  private static String removeLeadingSpaces(String s) {
    return s.replace(lineSep + " ", lineSep);
  }

  /**
   * Returns, as Texinfo, the displayed text of the {@code {@link ...}} or {@code {@linkplain ...}}
   * tag whose text is {@code tagText}. That is the tag's label if it has one, and otherwise its
   * reference, without a leading "#", with "#" written as ".", and with each run of whitespace
   * written as one space. For example, the displayed text of {@code {@link Foo#bar(int, int) the
   * bar method}} is "the bar method", and the displayed text of {@code {@link Foo#bar(int, int)}}
   * is "Foo.bar(int, int)". This method converts each inline tag in a label, such as {@code {@code
   * ...}}, to Texinfo, and it quotes each "@" in a label outside such tags.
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
    return quoteTexinfo(ref.replace('#', '.').replaceAll("\\s+", " "));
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
   * Returns {@code s}, converted from HTML to Texinfo. This method does not remove leading spaces;
   * see {@link #removeLeadingSpaces}.
   *
   * @param s a string of HTML
   * @param quoteAt True if this method quotes each "@" in {@code s}, so that it appears literally
   *     in the output; false if this method quotes each "@" except one that starts a Texinfo
   *     cross-reference command ({@code @ref}, {@code @xref}, or {@code @pxref}), which this method
   *     passes through along with the command's braces
   * @return {@code s}, converted to Texinfo
   */
  private static String htmlToTexinfo(String s, boolean quoteAt) {

    if (quoteAt) {
      s = s.replace("@", "@@");
    } else {
      s = atNotStartingXref.matcher(s).replaceAll("@@");
    }

    s = s.replace("{", "@{");
    s = s.replace("}", "@}");
    if (!quoteAt) {
      s = quotedXref.matcher(s).replaceAll("$1{$2}");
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
   * @param s a string of HTML
   * @return {@code s}, converted to Texinfo
   */
  public static String htmlToTexinfo(String s) {
    return htmlToTexinfo(removeLeadingSpaces(s), false);
  }
}
