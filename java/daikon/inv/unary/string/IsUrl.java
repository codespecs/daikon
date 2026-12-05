package daikon.inv.unary.string;

import daikon.PptSlice;
import daikon.Quant;
import daikon.inv.Invariant;
import daikon.inv.OutputFormat;
import java.net.URI;
import java.net.URISyntaxException;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.Locale;
import java.util.Set;
import org.checkerframework.checker.lock.qual.GuardSatisfied;
import org.checkerframework.checker.nullness.qual.EnsuresNonNullIf;
import org.checkerframework.checker.nullness.qual.Nullable;
import org.checkerframework.dataflow.qual.Pure;
import org.checkerframework.dataflow.qual.SideEffectFree;
import typequals.prototype.qual.Prototype;

/**
 * Indicates that the value of a string variable is always an http, https, or ftp URL, such as
 * {@code https://example.com/index.html}. Prints as {@code x is a URL}.
 *
 * <p>A string is a URL if {@link URI#URI(String)} parses it, its scheme is {@code http}, {@code
 * https}, or {@code ftp} (in any capitalization), and it has a host. Therefore, the string has the
 * syntax of RFC 2396, which {@code URI} implements. For example:
 *
 * <ul>
 *   <li>The host is a domain name such as {@code example.com} or {@code localhost}, an IPv4 address
 *       such as {@code 192.0.2.1}, or an IPv6 address in brackets such as {@code [2001:db8::1]}.
 *   <li>A domain name consists of ASCII letters, digits, hyphens, and dots; its last label starts
 *       with a letter; and none of its labels starts or ends with a hyphen. So neither {@code
 *       http://ex_ample.com/} nor a string whose domain name contains a non-ASCII character is a
 *       URL. An internationalized domain name must be in its ASCII form, as in {@code
 *       http://xn--r8jz45g.jp/}.
 *   <li>A character that RFC 2396 does not permit, such as a space or {@code |}, must be
 *       percent-encoded. Each percent sign must begin a percent escape of two hexadecimal digits,
 *       so {@code http://example.com/%zz} is not a URL.
 * </ul>
 *
 * <p>In addition, a port, if present, must be at most 65535; it can be empty, as in {@code
 * http://example.com:/}.
 */
public class IsUrl extends SingleStringMatches {

  /** UID for serialization. */
  static final long serialVersionUID = 20230704L;

  // Variables starting with dkconfig_ should only be set via the
  // daikon.config.Configuration interface.
  /** Boolean. True iff IsUrl invariants should be considered. */
  public static boolean dkconfig_enabled = Invariant.invariantEnabledDefault;

  /** The schemes of a URL, in lowercase. */
  // Not Set.of, which requires Java 9.
  private static final Set<String> SCHEMES =
      Collections.unmodifiableSet(new HashSet<>(Arrays.asList("http", "https", "ftp")));

  /** The largest port number. */
  private static final int MAX_PORT = 65535;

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
    return isUrl(v);
  }

  /**
   * Returns true if {@code s} is a URL, as defined by {@link IsUrl}.
   *
   * @param s a string, such as "https://example.com/index.html"
   * @return true if {@code s} is a URL
   */
  @Pure
  public static boolean isUrl(String s) {
    URI uri;
    try {
      uri = new URI(s);
    } catch (URISyntaxException e) {
      return false;
    }
    String scheme = uri.getScheme();
    // URI.getHost() is null unless the URI has an authority that consists of an optional user
    // information, a host, and an optional port.
    return scheme != null
        && SCHEMES.contains(scheme.toLowerCase(Locale.ROOT))
        && uri.getHost() != null
        && uri.getPort() <= MAX_PORT;
  }

  /**
   * Returns true if every non-null element of {@code seq} is a URL, as defined by {@link IsUrl}.
   * Null elements are ignored.
   *
   * @param seq a sequence, such as {"http://example.com", null}; its type is {@code Object[]} so
   *     that it can be the result of {@link Quant#collectObject(Object, String)}
   * @return true if {@code seq} is non-null and every non-null element of {@code seq} is a URL
   */
  @EnsuresNonNullIf(result = true, expression = "#1")
  @Pure
  public static boolean eltsAreUrls(@Nullable Object @Nullable [] seq) {
    return Quant.eltsSatisfy(seq, IsUrl::isUrl);
  }

  @SideEffectFree
  @Override
  public String format_using(@GuardSatisfied IsUrl this, OutputFormat format) {
    switch (format) {
      case CSHARPCONTRACT:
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
        return "daikon.inv.unary.string.IsUrl.isUrl(" + var().name_using(format) + ")";
      default:
        throw new Error("non-exhaustive switch: " + format);
    }
  }
}
