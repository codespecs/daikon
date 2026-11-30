package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import java.util.regex.Pattern;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always an email address. Prints as {@code x is
 * an email address}.
 *
 * <p>An email address must be at most 254 characters long, and its local part (before the "@") must
 * be at most 64 characters long; these are the limits that RFC 5321 imposes. The last label of a
 * domain name, such as {@code com} in {@code user@example.com}, must start with a letter, so {@code
 * user@1.2.3.4} is not an email address, but {@code user@[1.2.3.4]} is. This invariant does not
 * check the limit of 63 characters that DNS imposes on each label of a domain name.
 */
public class IsEmail extends SingleStringMatches {
  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsEmail invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /**
   * Matches an email address. Source: <a
   * href="https://emailregex.com/index.html">https://emailregex.com/index.html</a>.
   *
   * <p>Java's regex engine recurses once per iteration of a repeated group, so a repeated group
   * that can match an unbounded part of the input could overflow the stack. The length limit
   * prevents that.
   */
  public static final Pattern PATTERN =
      Pattern.compile(
          "^"
              // at most 254 characters, as RFC 5321 requires
              + "(?=[\\s\\S]{1,254}+\\z)"
              // username
              + ("("
                  // usernames with alphanumeric characters and some special characters
                  + "?:[a-z0-9!#$%&'*+/=?^_`{|}~-]+(?:\\.[a-z0-9!#$%&'*+/=?^_`{|}~-]+)*"
                  // or
                  + "|"
                  // usernames enclosed in double quotes; spaces are permitted within the quotes.
                  // The length is bounded because Java's regex engine recurses once per
                  // repetition of a group, so an unbounded repetition could overflow the stack on a
                  // long input.  The bound of 64 comes from RFC 5321's limit of 64 octets for the
                  // local part.  The two alternatives are disjoint (only the second starts with a
                  // backslash), so the possessive "{0,64}+" does not change the language.  It
                  // makes the engine match iteratively rather than recursing once per character.
                  + "\"(?:[\\x01-\\x08\\x0b\\x0c\\x0e-\\x1f\\x20\\x21\\x23-\\x5b\\x5d-\\x7f]|\\\\[\\x01-\\x09\\x0b\\x0c\\x0e-\\x7f]){0,64}+\")")
              // the username is at most 64 characters, as RFC 5321 requires
              + "(?<=^[\\s\\S]{1,64})"
              + "@"
              // domain
              + ("("
                  // domain names with alphanumeric characters and hyphens (separated by periods),
                  // whose last label (the top-level domain) starts with a letter
                  + "?:(?:[a-z0-9](?:[a-z0-9-]*[a-z0-9])?\\.)+[a-z](?:[a-z0-9-]*[a-z0-9])?"
                  // or
                  + "|"
                  // address literal enclosed in square brackets (RFC 5321 section 4.1.3)
                  + ("\\[(?:"
                      // IPv4 address.  RFC 5321 permits leading zeros, as in "[192.0.002.001]".
                      + "(?:(?:25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)\\.){3}(?:25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)"
                      // or
                      + "|"
                      // IPv6 address, tagged with "IPv6:"
                      + ("IPv6:" + IsUrl.IPV6)
                      // or
                      + "|"
                      // general address literal: a tag other than "IPv6", a colon, and content.
                      // As for the quoted local part, the length is bounded to avoid overflowing
                      // the stack; 255 is RFC 5321's limit on the length of a domain.
                      + "(?!IPv6:)[a-z0-9-]*[a-z0-9]:(?:[\\x01-\\x08\\x0b\\x0c\\x0e-\\x1f\\x21-\\x5a\\x5e-\\x7f]|\\\\[\\x01-\\x09\\x0b\\x0c\\x0e-\\x7f]){1,255}"
                      + ")\\]")
                  + ")")
              + "$",
          // Domain names are case-insensitive, and local parts commonly contain uppercase letters.
          Pattern.CASE_INSENSITIVE);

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
    return PATTERN.matcher(v).matches();
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsEmail this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
        // C# could use Regex.IsMatch with the same regular expression; this is not yet done.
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
        return "daikon.inv.unary.string.IsEmail.PATTERN.matcher("
            + var().name_using(format)
            + ").matches()";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
