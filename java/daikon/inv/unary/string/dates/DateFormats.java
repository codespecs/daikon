package daikon.inv.unary.string.dates;

import java.time.DateTimeException;
import java.time.LocalDate;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeFormatterBuilder;
import java.time.format.ResolverStyle;
import java.time.format.SignStyle;
import java.time.temporal.ChronoField;
import java.util.Locale;
import org.checkerframework.dataflow.qual.Pure;

/** Formatters, and related helper methods, used by the date and time invariants. */
public final class DateFormats {

  /** Do not instantiate. */
  private DateFormats() {
    throw new Error("Do not instantiate.");
  }

  /** The earliest year of a date that {@link #isDate} accepts. */
  static final int MIN_YEAR = 1900;

  /** The latest year of a date that {@link #isDate} accepts. */
  static final int MAX_YEAR = 2050;

  /**
   * Returns a formatter for {@code pattern} that rejects a nonexistent date or time, such as
   * February 30 or 24:00.
   *
   * @param pattern a pattern for {@link DateTimeFormatter#ofPattern(String)}, such as "dd/MM/uuuu"
   * @return a strict formatter for {@code pattern}
   */
  static DateTimeFormatter strict(String pattern) {
    return DateTimeFormatter.ofPattern(pattern, Locale.ROOT)
        .withResolverStyle(ResolverStyle.STRICT);
  }

  /**
   * Returns a formatter for {@code pattern} that rejects a nonexistent date, such as February 30,
   * and that requires the year to be exactly four digits with no sign. (The pattern letters "uuuu"
   * alone permit a longer year, such as "+02000".)
   *
   * @param pattern a pattern for {@link DateTimeFormatter#ofPattern(String)} that contains "uuuu"
   *     exactly once, such as "dd/MM/uuuu"
   * @return a strict formatter for {@code pattern}, whose year is exactly four digits
   */
  static DateTimeFormatter strictDate(String pattern) {
    int yearIndex = pattern.indexOf("uuuu");
    if (yearIndex == -1 || pattern.indexOf('u', yearIndex + 4) != -1) {
      throw new IllegalArgumentException("Pattern must contain \"uuuu\" exactly once: " + pattern);
    }
    DateTimeFormatterBuilder builder = new DateTimeFormatterBuilder();
    if (yearIndex > 0) {
      builder.appendPattern(pattern.substring(0, yearIndex));
    }
    builder.appendValue(ChronoField.YEAR, 4);
    if (yearIndex + 4 < pattern.length()) {
      builder.appendPattern(pattern.substring(yearIndex + 4));
    }
    return strict(builder);
  }

  /**
   * Returns a formatter for {@code builder} that rejects a nonexistent date or time, such as
   * February 30 or 24:00.
   *
   * @param builder a builder of a formatter
   * @return a strict formatter for {@code builder}
   */
  static DateTimeFormatter strict(DateTimeFormatterBuilder builder) {
    return builder.toFormatter(Locale.ROOT).withResolverStyle(ResolverStyle.STRICT);
  }

  /**
   * Returns a builder whose formatter parses an hour of 1 or 2 digits, as in "9" or "09", in the
   * given field.
   *
   * @param hourField the field of the hour, such as {@link ChronoField#HOUR_OF_DAY}
   * @return a builder whose formatter parses an hour of 1 or 2 digits
   */
  static DateTimeFormatterBuilder hour(ChronoField hourField) {
    return new DateTimeFormatterBuilder().appendValue(hourField, 1, 2, SignStyle.NOT_NEGATIVE);
  }

  /**
   * Returns true if {@code formatter} parses {@code s}, and {@code s} is a date or time that
   * exists.
   *
   * @param s a string, such as "9:05"
   * @param formatter a strict formatter, such as one that {@link #strict} returns
   * @return true if {@code formatter} parses {@code s}
   */
  @Pure
  static boolean parses(String s, DateTimeFormatter formatter) {
    try {
      formatter.parse(s);
      return true;
    } catch (DateTimeException e) {
      return false;
    }
  }

  /**
   * Returns true if one of {@code formatters} parses {@code s} to a date that exists, in a year
   * from 1900 to 2050.
   *
   * @param s a string, such as "25.01.2019"
   * @param formatters strict formatters, such as ones that {@link #strict} returns
   * @return true if one of {@code formatters} parses {@code s} to a date from 1900 to 2050
   */
  @Pure
  static boolean isDate(String s, DateTimeFormatter... formatters) {
    for (DateTimeFormatter formatter : formatters) {
      try {
        int year = LocalDate.parse(s, formatter).getYear();
        return MIN_YEAR <= year && year <= MAX_YEAR;
      } catch (DateTimeException e) {
        // Try the next formatter.
      }
    }
    return false;
  }
}
