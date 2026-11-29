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
   */
  public static final Pattern PATTERN =
      Pattern.compile(
          // username
          ("^("
                  // usernames with alphanumeric characters and some special characters
                  + "?:[a-z0-9!#$%&'*+/=?^_`{|}~-]+(?:\\.[a-z0-9!#$%&'*+/=?^_`{|}~-]+)*"
                  // or
                  + "|"
                  // usernames enclosed in double quotes; spaces are permitted within the quotes.
                  // The two alternatives are disjoint (only the second starts with a backslash),
                  // so the possessive "*+" does not change the language.  It makes the engine
                  // match iteratively rather than recursing once per character, which would
                  // overflow the stack on long inputs.
                  + "\"(?:[\\x01-\\x08\\x0b\\x0c\\x0e-\\x1f\\x20\\x21\\x23-\\x5b\\x5d-\\x7f]|\\\\[\\x01-\\x09\\x0b\\x0c\\x0e-\\x7f])*+\")")
              + "@"
              // domain
              + ("("
                  // domain names with alphanumeric characters and hyphens (separated by periods)
                  + "?:(?:[a-z0-9](?:[a-z0-9-]*[a-z0-9])?\\.)+[a-z0-9](?:[a-z0-9-]*[a-z0-9])?"
                  // or
                  + "|"
                  // address literal enclosed in square brackets (RFC 5321 section 4.1.3)
                  + ("\\[(?:"
                      // IPv4 address
                      + "(?:(?:25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)\\.){3}(?:25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)"
                      // or
                      + "|"
                      // IPv6 address, tagged with "IPv6:"
                      + ("IPv6:" + IsUrl.IPV6)
                      // or
                      + "|"
                      // general address literal: a tag other than "IPv6", a colon, and content
                      + "(?!IPv6:)[a-z0-9-]*[a-z0-9]:(?:[\\x01-\\x08\\x0b\\x0c\\x0e-\\x1f\\x21-\\x5a\\x5e-\\x7f]|\\\\[\\x01-\\x09\\x0b\\x0c\\x0e-\\x7f])+"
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
   * @param ppt the slice with the variable of interest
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
    if (format != OutputFormat.DAIKON) {
      return format_unimplemented(format);
    }
    return var().name() + " is an email address";
  }
}
