package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import java.util.regex.Pattern;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.regex.qual.Regex;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always an http, https, or ftp URL. Prints as
 * {@code x is a URL}.
 *
 * <p>The URL's host must be a domain name with a top-level domain such as {@code .com}, a bracketed
 * IPv6 address, or an IPv4 address. A domain name must be at most 253 characters long, which is the
 * limit that DNS imposes, and must not contain an underscore. A domain name must not end with a
 * dot, so the fully qualified name {@code http://example.com./} is not a URL. This invariant does
 * not check the limit of 63 characters that DNS imposes on each label of a domain name. An IPv4
 * address must not be in the loopback, link-local, or private ranges (127.0.0.0/8, 169.254.0.0/16,
 * 10.0.0.0/8, 172.16.0.0/12, and 192.168.0.0/16); its first octet must not be 0, nor 224 or more
 * (multicast and reserved addresses); and it must not end in .0 or .255. Therefore, this invariant
 * does not hold for a variable that holds URLs such as {@code http://localhost:8080/}, {@code
 * http://192.168.1.5/}, or {@code http://224.0.0.1/}. IPv6 addresses have no such restriction, so
 * {@code http://[::1]/} is a URL, but an IPv6 address must not have a zone identifier, as in {@code
 * http://[fe80::1%25eth0]/}. A port, if present, must be at most 65535; it can be empty, as in
 * {@code http://example.com:/}. Each percent sign in the path, query, or fragment must begin a
 * percent escape of two hexadecimal digits, so {@code http://example.com/%zz} is not a URL.
 */
public class IsUrl extends SingleStringMatches {

  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsUrl invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** Matches 16 bits of an IPv6 address, as 1 to 4 hex digits ({@code h16} in RFC 3986). */
  private static final @Regex String H16 = "[0-9a-fA-F]{1,4}";

  /**
   * Matches a decimal number from 0 to 255, without leading zeros ({@code dec-octet} in RFC 3986).
   */
  private static final @Regex String DEC_OCTET = "(?:25[0-5]|2[0-4]\\d|1\\d\\d|[1-9]?\\d)";

  /** Matches a dotted-decimal IPv4 address ({@code IPv4address} in RFC 3986). */
  private static final @Regex String IPV4 = DEC_OCTET + "(?:\\." + DEC_OCTET + "){3}";

  /** Matches the low-order 32 bits of an IPv6 address ({@code ls32} in RFC 3986). */
  private static final @Regex String LS32 = "(?:" + H16 + ":" + H16 + "|" + IPV4 + ")";

  /**
   * Returns a regex for 0 to {@code n} groups of {@code h16}, each followed by a colon, and then a
   * final {@code h16}; the whole is optional. This is {@code [ *n( h16 ":" ) h16 ]} in RFC 3986.
   *
   * @param n a maximum number of colon-terminated groups before the final group
   * @return a regex for an optional sequence of 1 to {@code n + 1} colon-separated groups
   */
  @SuppressWarnings("regex:return") // a "{0,n}" quantifier with a nonnegative int is legal
  private static @Regex String h16Prefix(int n) {
    return "(?:(?:" + H16 + ":){0," + n + "}" + H16 + ")?";
  }

  /** Matches an IPv6 address ({@code IPv6address} in RFC 3986), not including brackets. */
  static final @Regex String IPV6 =
      "(?:"
          + ("(?:" + H16 + ":){6}" + LS32)
          + ("|::(?:" + H16 + ":){5}" + LS32)
          + ("|(?:" + H16 + ")?::(?:" + H16 + ":){4}" + LS32)
          + ("|" + h16Prefix(1) + "::(?:" + H16 + ":){3}" + LS32)
          + ("|" + h16Prefix(2) + "::(?:" + H16 + ":){2}" + LS32)
          + ("|" + h16Prefix(3) + "::" + H16 + ":" + LS32)
          + ("|" + h16Prefix(4) + "::" + LS32)
          + ("|" + h16Prefix(5) + "::" + H16)
          + ("|" + h16Prefix(6) + "::")
          + ")";

  /**
   * Matches a URL. Source: <a
   * href="https://mathiasbynens.be/demo/url-regex">https://mathiasbynens.be/demo/url-regex</a>
   *
   * <p>Java's regex engine recurses once per iteration of a repeated group, so a repeated group
   * that can match an unbounded part of the input could overflow the stack. Therefore, each part of
   * this regex that contains a repeated group is bounded in length, is written without a repeated
   * group, or uses a possessive quantifier, which the engine matches iteratively.
   */
  public static final Pattern PATTERN =
      Pattern.compile(
          "^"
              // Protocol of the URL: 'http', 'https', or 'ftp', followed by '://'.
              // Scheme names are case-insensitive.
              + "(?:(?i:https?|ftp)://)"
              // Optional user information, for URLs containing "...username:password@...".
              // Only the characters that RFC 3986 permits in userinfo (unreserved, sub-delims,
              // ":", and percent escapes), so that it cannot consume a "/" that ends the authority.
              // The lookahead requires every "%" to start a percent escape, which avoids a repeated
              // group of the form (?:[...]|%XX)+.
              + "(?:(?![\\w.~!$&'()*+,;=:%-]*%(?![0-9a-fA-F]{2}))[\\w.~!$&'()*+,;=:%-]+@)?"

              // IPv6 address in brackets, OR IPv4 address, OR domain name
              + ("(?:"
                  // IPv6 address, enclosed in brackets
                  + ("\\[" + IPV6 + "\\]")
                  + "|"
                  // Reserved IPv4 address ranges: forbid matching via negative lookahead.
                  // These apply only to the IPv4 alternative, not to a domain name such as
                  // "192.168.1.2.example.com".
                  // 10.x.x.x
                  + "(?!10(?:\\.\\d{1,3}){3})"
                  // Loopback address
                  + "(?!127(?:\\.\\d{1,3}){3})"
                  // Link-local address
                  + "(?!169\\.254(?:\\.\\d{1,3}){2})"
                  // Private network
                  + "(?!192\\.168(?:\\.\\d{1,3}){2})"
                  // Private network (2)
                  + "(?!172\\.(?:1[6-9]|2\\d|3[0-1])(?:\\.\\d{1,3}){2})"
                  // IPv4 address, without leading zeros in any octet.  The first octet excludes
                  // multicast and reserved addresses; the last octet excludes 0 and 255.
                  + "(?:[1-9]\\d?|1\\d\\d|2[01]\\d|22[0-3])(?:\\.(?:[1-9]?\\d|1\\d\\d|2[0-4]\\d|25[0-5])){2}(?:\\.(?:[1-9]\\d?|1\\d\\d|2[0-4]\\d|25[0-4]))"
                  + "|"
                  // Domain name, at most 253 characters long: it is followed by a port, a path,
                  // a query, a fragment, or the end of the URL.
                  + "(?=[^:/?#]{1,253}+(?![^:/?#]))"
                  // A label consists of ASCII letters and digits, non-ASCII characters, and
                  // hyphens.  It cannot contain an underscore, which a host name does not permit.
                  // Each label is written as runs of non-hyphen characters
                  // separated by one or more hyphens (as in "xn--"), so a label neither starts nor
                  // ends with a hyphen.  Because the runs and the separators use disjoint
                  // characters, there is no ambiguity and no exponential backtracking.
                  + "(?:[a-zA-Z0-9\\x{00a1}-\\x{ffff}]+(?:-+[a-zA-Z0-9\\x{00a1}-\\x{ffff}]+)*)(?:\\.[a-zA-Z0-9\\x{00a1}-\\x{ffff}]+(?:-+[a-zA-Z0-9\\x{00a1}-\\x{ffff}]+)*)*"
                  // Top-level domain: letters, or an internationalized domain name in its
                  // ASCII ("xn--") form, such as "xn--p1ai".
                  + "(?:\\.(?:[a-zA-Z\\x{00a1}-\\x{ffff}]{2,}|(?i:xn)--[a-zA-Z0-9]+(?:-[a-zA-Z0-9]+)*))"
                  // end of IPv6 address OR IPv4 address OR domain name
                  + ")")
              // Optional port number, from 0 to 65535, possibly with leading zeros.  The port can
              // be empty, as in "http://example.com:/", which RFC 3986 permits.
              + "(?::(?:0*(?:6553[0-5]|655[0-2]\\d|65[0-4]\\d\\d|6[0-4]\\d{3}|[1-5]\\d{4}|\\d{1,4}))?)?"
              // Optional path, query, or fragment.  Every "%" must start a percent escape of two
              // hexadecimal digits (RFC 3986 section 2.1).  The alternatives are disjoint, so the
              // possessive "*+" does not change the language.  It makes the engine match
              // iteratively rather than recursing once per character, which would overflow the
              // stack on long inputs.
              + "(?:[/?#](?:[^\\s%]|%[0-9a-fA-F]{2})*+)?"
              + "$");

  //
  // Required methods
  //

  /**
   * Creates a new IsUrl.
   *
   * @param ppt a slice with the variable of interest
   */
  private IsUrl(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsUrl. */
  private @Prototype IsUrl() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsUrl proto = new @Prototype IsUrl();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsUrl get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsUrl instantiate_dyn(@Prototype IsUrl this, PptSlice slice) {
    return new IsUrl(slice);
  }

  @Override
  protected boolean matches(String v) {
    return PATTERN.matcher(v).matches();
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsUrl this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch with the same regular expression; this is not yet done.
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is a URL";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.IsUrl.PATTERN.matcher("
            + var().name_using(format)
            + ").matches()";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
