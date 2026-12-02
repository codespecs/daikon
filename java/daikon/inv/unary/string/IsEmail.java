package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.Quant;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import java.net.Inet4Address;
import java.net.Inet6Address;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.EnsuresNonNullIf;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always an email address, such as {@code
 * user@example.com}. Prints as {@code x is an email address}.
 *
 * <p>An email address is a {@code Mailbox} as defined by RFC 5321 section 4.1.2: a local part, an
 * "@", and a domain.
 *
 * <ul>
 *   <li>The local part is either a dot-atom, such as {@code first.last+tag}, or a quoted string,
 *       such as {@code "john doe"}. A dot-atom consists of atoms separated by single dots, where an
 *       atom consists of ASCII letters, digits, and the characters {@code !#$%&'*+-/=?^_`{|}~}. A
 *       quoted string can contain any printable ASCII character or space; within it, a double quote
 *       or backslash must be escaped by a backslash.
 *   <li>The domain is either a domain name or an address literal. A domain name, such as {@code
 *       example.com}, has at least two labels, separated by dots. Each label consists of ASCII
 *       letters, digits, and hyphens, and it does not start or end with a hyphen. The last label
 *       starts with a letter, so {@code user@1.2.3.4} is not an email address, but {@code
 *       user@[1.2.3.4]} is. An address literal is in square brackets. It is an IPv4 address such as
 *       {@code [192.0.2.1]}, an IPv6 address such as {@code [IPv6:2001:db8::1]}, or a tag, a colon,
 *       and printable ASCII characters other than brackets and backslash, as in {@code [tag:abc]}.
 *   <li>An email address is at most 254 characters long, and its local part is at most 64
 *       characters long; these are the limits that RFC 5321 imposes.
 * </ul>
 *
 * <p>This invariant does not check the limit of 63 characters that DNS imposes on each label of a
 * domain name.
 */
public class IsEmail extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsEmail invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** The maximum length of an email address. */
  private static final int MAX_LENGTH = 254;

  /** The maximum length of the local part of an email address. */
  private static final int MAX_LOCAL_PART_LENGTH = 64;

  /** Matches a dot-atom local part, such as {@code first.last+tag}. */
  private static final Pattern DOT_ATOM =
      Pattern.compile("[a-zA-Z0-9!#$%&'*+/=?^_`{|}~-]+(?:\\.[a-zA-Z0-9!#$%&'*+/=?^_`{|}~-]+)*");

  /**
   * Matches a quoted-string local part, such as {@code "john doe"}: printable ASCII characters and
   * spaces, in which a double quote or backslash is escaped by a backslash.
   */
  private static final Pattern QUOTED_STRING = Pattern.compile("\"(?:[ !#-\\[\\]-~]|\\\\[ -~])*\"");

  /**
   * Matches a domain name with at least two labels, such as {@code example.com}, whose last label
   * starts with a letter.
   */
  private static final Pattern DOMAIN_NAME =
      Pattern.compile(
          "(?:[a-zA-Z0-9](?:[a-zA-Z0-9-]*[a-zA-Z0-9])?\\.)+[a-zA-Z](?:[a-zA-Z0-9-]*[a-zA-Z0-9])?");

  /**
   * Matches the content of an IPv4 address literal, such as {@code 192.0.2.1}, but without checking
   * that each number is at most 255.
   */
  private static final Pattern IPV4_DIGITS = Pattern.compile("\\d{1,3}(?:\\.\\d{1,3}){3}");

  /**
   * Matches the characters of an IPv6 address, such as {@code 2001:db8::1}. Unlike {@link
   * Inet6Address#ofLiteral}, it does not permit brackets or a zone identifier, as in {@code
   * fe80::1%1}.
   */
  private static final Pattern IPV6_CHARS = Pattern.compile("[0-9a-fA-F:.]+");

  /**
   * Matches the content of a general address literal, such as {@code tag:abc}: a tag, a colon, and
   * printable ASCII characters other than brackets and backslash.
   */
  private static final Pattern GENERAL_LITERAL =
      Pattern.compile("[a-zA-Z0-9-]*[a-zA-Z0-9]:[!-Z^-~]+");

  //
  // Required methods
  //

  /**
   * Creates a new IsEmail.
   *
   * @param ppt a slice with the variable of interest
   */
  private IsEmail(PptSlice ppt) {
    super(ppt);
  }

  /** Creates a new prototype IsEmail. */
  private @Prototype IsEmail() {
    super();
  }

  /** The prototype invariant. */
  private static @Prototype IsEmail proto = new @Prototype IsEmail();

  /**
   * Returns the prototype invariant.
   *
   * @return the prototype invariant
   */
  public static @Prototype IsEmail get_proto() {
    return proto;
  }

  @Override
  public boolean enabled() {
    return dkconfig_enabled;
  }

  @Override
  public IsEmail instantiate_dyn(@Prototype IsEmail this, PptSlice slice) {
    return new IsEmail(slice);
  }

  @Override
  protected boolean matches(String v) {
    return isEmail(v);
  }

  /**
   * Returns true if {@code s} is an email address, as defined by {@link IsEmail}.
   *
   * @param s a string, such as "user@example.com"
   * @return true if {@code s} is an email address
   */
  @Pure
  public static boolean isEmail(String s) {
    // Checking the length first also prevents a stack overflow: Java's regex engine recurses once
    // per iteration of a repeated group, such as the labels of DOMAIN_NAME.
    if (s.length() > MAX_LENGTH) {
      return false;
    }
    // A quoted local part can contain "@", so the local part ends where its regex stops matching.
    Matcher localPart = (s.startsWith("\"") ? QUOTED_STRING : DOT_ATOM).matcher(s);
    if (!localPart.lookingAt()) {
      return false;
    }
    int at = localPart.end();
    if (at > MAX_LOCAL_PART_LENGTH || at == s.length() || s.charAt(at) != '@') {
      return false;
    }
    String domain = s.substring(at + 1);
    if (!(domain.startsWith("[") && domain.endsWith("]"))) {
      return DOMAIN_NAME.matcher(domain).matches();
    }
    String literal = domain.substring(1, domain.length() - 1);
    if (IPV4_DIGITS.matcher(literal).matches()) {
      return isAddress(literal, false);
    }
    if (literal.regionMatches(true, 0, "IPv6:", 0, 5)) {
      String address = literal.substring(5);
      return IPV6_CHARS.matcher(address).matches() && isAddress(address, true);
    }
    return GENERAL_LITERAL.matcher(literal).matches();
  }

  /**
   * Returns true if {@code s} is an IP address literal.
   *
   * @param s a string, such as "192.0.2.1" or "2001:db8::1"
   * @param ipv6 true if {@code s} should be an IPv6 address, false if it should be an IPv4 address
   * @return true if {@code s} is an IPv6 address (if {@code ipv6} is true) or an IPv4 address (if
   *     {@code ipv6} is false)
   */
  @Pure
  private static boolean isAddress(String s, boolean ipv6) {
    try {
      if (ipv6) {
        Inet6Address.ofLiteral(s);
      } else {
        Inet4Address.ofLiteral(s);
      }
      return true;
    } catch (IllegalArgumentException e) {
      return false;
    }
  }

  /**
   * Returns true if every non-null element of {@code seq} is an email address, as defined by {@link
   * IsEmail}. Null elements are ignored.
   *
   * @param seq a sequence, such as {"user@example.com", null}; its type is {@code Object[]} so that
   *     it can be the result of {@link Quant#collectObject(Object, String)}
   * @return true if {@code seq} is non-null and every non-null element of {@code seq} is an email
   *     address
   */
  @EnsuresNonNullIf(result = true, expression = "#1")
  @Pure
  public static boolean eltsAreEmails(@Nullable Object @Nullable [] seq) {
    return Quant.eltsSatisfy(seq, IsEmail::isEmail);
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsEmail this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        return format_unimplemented(format);
      case ESCJAVA:
      case SIMPLIFY:
        // ESC/Java and Simplify cannot reason about string contents.
        return format_unimplemented(format);
      case DAIKON:
        return var().name() + " is an email address";
      case DBCJAVA:
      case JAVA:
      case JML:
        return "daikon.inv.unary.string.IsEmail.isEmail(" + var().name_using(format) + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
