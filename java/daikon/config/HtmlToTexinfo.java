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
   * Matches the start of a Javadoc inline tag, such as {@code {@code ...}} or {@code {@value
   * ...}}, through the whitespace that follows the tag's name. Group 1 is the tag's name, such as
   * "code".
   */
  private static final @Regex(1) Pattern javadocInlineTagStart =
      Pattern.compile("\\{@(\\w+)(?=[\\s}])\\s*");

  /**
   * Matches an "@" that does not start a Texinfo cross-reference, that is, an "@" that is not
   * followed by "ref{", "xref{", or "pxref{".
   */
  private static final Pattern atNotStartingXref = Pattern.compile("@(?!(?:ref|xref|pxref)\\{)");

  /**
   * Returns {@code s}, in which each Texinfo cross-reference command whose braces have been quoted,
   * as in "@xref@{Node name@}", has its outer braces unquoted, as in "@xref{Node name}". The outer
   * closing brace is the "@}" that balances the command's "@{", so quoted braces within the
   * argument, as in "@xref@{Node,,Set @{x@}, manual@}", remain quoted. A command with no balancing
   * "@}" is left unchanged. Unquoted braces, such as those of a "&#64;code{...}" command, do not
   * affect the matching.
   *
   * @param s Texinfo text in which each "@", "{", and "}" from the source text is quoted, except
   *     each "@" that starts a cross-reference command
   * @return {@code s}, with the outer braces of each cross-reference command unquoted
   */
  private static String unquoteXrefBraces(String s) {
    StringBuilder result = new StringBuilder(s);
    int i = 0;
    while (i < result.length()) {
      if (result.charAt(i) != '@') {
        i++;
        continue;
      }
      int argStart = xrefArgStart(result, i);
      if (argStart == -1) {
        // Skip a two-character Texinfo token such as "@@" or "@{".
        i += 2;
        continue;
      }
      // argStart is just after "@{"; find the balancing "@}".
      int depth = 1;
      int j = argStart;
      int close = -1;
      while (j < result.length() - 1) {
        if (result.charAt(j) != '@') {
          j++;
          continue;
        }
        char next = result.charAt(j + 1);
        if (next == '{') {
          depth++;
        } else if (next == '}') {
          depth--;
          if (depth == 0) {
            close = j;
            break;
          }
        }
        j += 2;
      }
      if (close == -1) {
        i = argStart;
        continue;
      }
      // Unquote the closing brace first, so that argStart remains valid.
      result.deleteCharAt(close);
      result.deleteCharAt(argStart - 2);
      // Continue just after the opening brace, to handle any cross-references in the argument.
      i = argStart - 1;
    }
    return result.toString();
  }

  /**
   * If a cross-reference command with a quoted opening brace, such as "@xref@{", starts at index
   * {@code i} of {@code s}, returns the index just after that "@{". Otherwise, returns -1.
   *
   * @param s a string
   * @param i an index into {@code s} at which an "@" appears
   * @return the index just after the "@{" of a cross-reference command at {@code i}, or -1
   */
  private static int xrefArgStart(CharSequence s, int i) {
    for (String command : new String[] {"@ref@{", "@xref@{", "@pxref@{"}) {
      if (s.length() - i >= command.length()
          && s.subSequence(i, i + command.length()).toString().equals(command)) {
        return i + command.length();
      }
    }
    return -1;
  }

  /**
   * Returns {@code s}, converted from Javadoc-flavored HTML to Texinfo.
   *
   * <p>In particular, handles extra tags that may occur in Javadoc code. Each "@" appears literally
   * in the output, except one that starts a Texinfo cross-reference command outside inline tags,
   * such as {@code @xref{Node}}.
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
   * {@code {@value ...}}, literally, including any inline tags nested within it.
   *
   * @param s a string of Javadoc-flavored HTML
   * @param quoteAt True if this method quotes each "@" outside inline tags, so that it appears
   *     literally in the output; false if this method quotes each such "@" except one that starts a
   *     Texinfo cross-reference command such as {@code @xref{Node}}, which this method passes
   *     through
   * @return {@code s}, converted to Texinfo
   */
  private static String javadocHtmlToTexinfo(String s, boolean quoteAt) {
    StringBuilder result = new StringBuilder();
    // The text in s[pos, searchFrom) has been examined but not yet appended to result.
    int pos = 0;
    int searchFrom = 0;
    Matcher m = javadocInlineTagStart.matcher(s);
    while (m.find(searchFrom)) {
      String tagName = s.substring(m.start(1), m.end(1));
      boolean supported =
          switch (tagName) {
            case "code", "literal", "link", "linkplain" -> true;
            default -> false;
          };
      int tagEnd = closingBraceIndex(s, m.start());
      if (tagEnd == -1) {
        if (supported) {
          // The tag has no closing brace.  Treat the rest of s as text.
          break;
        }
        // Treat this unclosed, unsupported tag's start as text, and keep searching after it.
        searchFrom = m.end();
        continue;
      }
      result.append(htmlToTexinfo(s.substring(pos, m.start()), quoteAt));
      String tagText = s.substring(m.end(), tagEnd);
      switch (tagName) {
        case "code" -> result.append("@code{").append(quoteTexinfo(tagText)).append("}");
        case "literal" -> result.append(quoteTexinfo(tagText));
        case "link" -> result.append("@code{").append(linkToTexinfo(tagText)).append("}");
        case "linkplain" -> result.append(linkToTexinfo(tagText));
        // Show an unsupported tag literally, without converting any inline tags nested within it.
        default -> result.append(htmlToTexinfo(s.substring(m.start(), tagEnd + 1), true));
      }
      pos = tagEnd + 1;
      searchFrom = pos;
    }
    result.append(htmlToTexinfo(s.substring(pos, s.length()), quoteAt));
    if (quoteAt) {
      return result.toString();
    }
    // Unquote cross-reference braces only after joining the segments, because an inline tag can
    // appear within a cross-reference's argument, as in "@xref{Node,,the {@link Foo} class}".
    // Each "@" within an inline tag's output is either quoted or starts a command such as "@code"
    // whose braces are unquoted, so that output does not affect the matching.
    return unquoteXrefBraces(result.toString());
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
        // An unbalanced closing delimiter does not prevent whitespace from ending the reference.
        parenDepth = Math.max(0, parenDepth - 1);
      } else if (c == '<') {
        angleDepth++;
      } else if (c == '>') {
        angleDepth = Math.max(0, angleDepth - 1);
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
   *     cross-reference command ({@code @ref}, {@code @xref}, or {@code @pxref}, followed by "{"),
   *     which this method passes through. Either way, this method quotes each brace; when {@code
   *     quoteAt} is false, the caller should pass the result through {@link #unquoteXrefBraces}.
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
   * Returns {@code s}, converted from HTML to Texinfo. Each "@" appears literally in the output,
   * except one that starts a Texinfo cross-reference command, such as {@code @xref{Node}}.
   *
   * @param s a string of HTML
   * @return {@code s}, converted to Texinfo
   */
  public static String htmlToTexinfo(String s) {
    return unquoteXrefBraces(htmlToTexinfo(removeLeadingSpaces(s), false));
  }
}
