package agora;

import java.util.ArrayList;
import java.util.LinkedList;
import java.util.List;

public class AgoraTest {

  public static void main(String[] args) {
    AgoraTest a = new AgoraTest();
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());
    a.emptySequence(new ArrayList<>());
    a.emptySequence(new LinkedList<>());

    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));
    a.emptyString(new String(""));

    // Numeric values only.
    a.stringParameter2("22");
    a.stringParameter2("122");
    a.stringParameter2("-322");
    a.stringParameter2("3.14159");
    a.stringParameter2("1.618");
    a.stringParameter2("-333333333");
    a.stringParameter2("1234567890");
    a.stringParameter2("22");
    a.stringParameter2("22");

    // Numeric values, plus one non-numeric value.
    a.stringParameter1("22");
    a.stringParameter1("122");
    a.stringParameter1("-322");
    a.stringParameter1("3.14159");
    a.stringParameter1("1.618");
    a.stringParameter1("-333333333");
    a.stringParameter1("1234567890");
    a.stringParameter1("22");
    a.stringParameter1("22");
    a.stringParameter1("");

    // URLs only.
    a.urlParameter("http://example.com");
    a.urlParameter("https://www.example.org/path?q=1");
    a.urlParameter("ftp://ftp.example.net/file.txt");
    a.urlParameter("http://93.184.216.34/");
    a.urlParameter("https://example.xn--p1ai/");
    a.urlParameter("http://[2001:db8::1]:8080/");
    a.urlParameter("http://example.com");
    a.urlParameter("https://www.example.org/path?q=1");

    // Email addresses only.
    a.emailParameter("user@example.com");
    a.emailParameter("first.last@example.org");
    a.emailParameter("a+b@sub.example.net");
    a.emailParameter("x@[192.0.2.1]");
    a.emailParameter("user@example.co.uk");
    a.emailParameter("user@example.com");
    a.emailParameter("first.last@example.org");
    a.emailParameter("a+b@sub.example.net");

    // A single numeric value.  `s.toString == "42"` makes `s.toString is numeric` redundant.
    a.oneNumericValue("42");
    a.oneNumericValue("42");
    a.oneNumericValue("42");
    a.oneNumericValue("42");
    a.oneNumericValue("42");
    a.oneNumericValue("42");

    // Arrays of numeric values, with some null elements.
    a.numericArray(new String[] {"1", "2", "3"});
    a.numericArray(new String[] {"10", "-20.5"});
    a.numericArray(new String[] {"1,000", null});
    a.numericArray(new String[] {"7", "8", "9", "10"});
    a.numericArray(new String[] {});
    a.numericArray(new String[] {"3.14159", "-1"});
    a.numericArray(new String[] {"1", "2", "3"});
    a.numericArray(new String[] {"10", "-20.5"});

    // Arrays whose elements are all null.  No format invariant is justified.
    a.nullArray(new String[] {null, null});
    a.nullArray(new String[] {null});
    a.nullArray(new String[] {});
    a.nullArray(new String[] {null, null, null});
    a.nullArray(new String[] {null, null});
    a.nullArray(new String[] {null});

    // Dates in DD/MM/YYYY format.  Each day is greater than 12, so no date is in MM/DD/YYYY format.
    a.dateDDMMYYYY("25/12/2020");
    a.dateDDMMYYYY("28-02-1999");
    a.dateDDMMYYYY("31.12.2049");
    a.dateDDMMYYYY("29/02/2020");
    a.dateDDMMYYYY("13/01/1900");
    a.dateDDMMYYYY("25/12/2020");
    a.dateDDMMYYYY("28-02-1999");
    a.dateDDMMYYYY("31.12.2049");

    // Dates in MM/DD/YYYY format.  Each day is greater than 12, so no date is in DD/MM/YYYY format.
    a.dateMMDDYYYY("12/25/2020");
    a.dateMMDDYYYY("02-28-1999");
    a.dateMMDDYYYY("12.31.2049");
    a.dateMMDDYYYY("02/29/2020");
    a.dateMMDDYYYY("01/13/1900");
    a.dateMMDDYYYY("12/25/2020");
    a.dateMMDDYYYY("02-28-1999");
    a.dateMMDDYYYY("12.31.2049");

    // Dates in YYYY-MM-DD format.
    a.dateYYYYMMDD("2020-12-25");
    a.dateYYYYMMDD("1999/02/28");
    a.dateYYYYMMDD("2049.12.31");
    a.dateYYYYMMDD("20200229");
    a.dateYYYYMMDD("1900-01-13");
    a.dateYYYYMMDD("2020-12-25");
    a.dateYYYYMMDD("1999/02/28");
    a.dateYYYYMMDD("2049.12.31");

    // Dates in YYYY-MM-DD format, plus one date whose year is out of range.
    a.dateYYYYMMDDOutOfRange("2020-12-25");
    a.dateYYYYMMDDOutOfRange("1999-02-28");
    a.dateYYYYMMDDOutOfRange("2049-12-31");
    a.dateYYYYMMDDOutOfRange("2020-02-29");
    a.dateYYYYMMDDOutOfRange("1900-01-13");
    a.dateYYYYMMDDOutOfRange("2020-12-25");
    a.dateYYYYMMDDOutOfRange("1999-02-28");
    a.dateYYYYMMDDOutOfRange("2051-12-31");

    // Times of day in 24-hour format.
    a.timeOfDay("9:05");
    a.timeOfDay("23:59");
    a.timeOfDay("00:00");
    a.timeOfDay("12:30");
    a.timeOfDay("17:45");
    a.timeOfDay("9:05");
    a.timeOfDay("23:59");
    a.timeOfDay("00:00");

    // Times of day in 24-hour format, with seconds.
    a.timeOfDayWithSeconds("9:05:00");
    a.timeOfDayWithSeconds("23:59:59");
    a.timeOfDayWithSeconds("00:00:01");
    a.timeOfDayWithSeconds("12:30:15");
    a.timeOfDayWithSeconds("17:45:30");
    a.timeOfDayWithSeconds("9:05:00");
    a.timeOfDayWithSeconds("23:59:59");
    a.timeOfDayWithSeconds("00:00:01");

    // Times of day in 12-hour format.
    a.timeOfDayAMPM("1:30 PM");
    a.timeOfDayAMPM("12:00am");
    a.timeOfDayAMPM("11:59 pm");
    a.timeOfDayAMPM("9:05 AM");
    a.timeOfDayAMPM("10:15PM");
    a.timeOfDayAMPM("1:30 PM");
    a.timeOfDayAMPM("12:00am");
    a.timeOfDayAMPM("11:59 pm");

    // Timestamps.
    a.timestamp("2020-12-25T13:45:30Z");
    a.timestamp("2020-02-29T00:00:00.123Z");
    a.timestamp("1999-01-31T23:59:59Z");
    a.timestamp("2049-12-31T12:00:00.000Z");
    a.timestamp("1900-01-01T00:00:00Z");
    a.timestamp("2020-12-25T13:45:30Z");
    a.timestamp("2020-02-29T00:00:00.123Z");
    a.timestamp("1999-01-31T23:59:59Z");

    // Arrays of dates, times, and timestamps, with some null elements.
    a.dateDDMMYYYYArray(new String[] {"25/12/2020", "28-02-1999"});
    a.dateDDMMYYYYArray(new String[] {"31.12.2049", null});
    a.dateDDMMYYYYArray(new String[] {"29/02/2020", "13/01/1900", "25/12/2020"});
    a.dateDDMMYYYYArray(new String[] {});
    a.dateDDMMYYYYArray(new String[] {"25/12/2020", "28-02-1999"});
    a.dateDDMMYYYYArray(new String[] {"31.12.2049", null});

    a.dateMMDDYYYYArray(new String[] {"12/25/2020", "02-28-1999"});
    a.dateMMDDYYYYArray(new String[] {"12.31.2049", null});
    a.dateMMDDYYYYArray(new String[] {"02/29/2020", "01/13/1900", "12/25/2020"});
    a.dateMMDDYYYYArray(new String[] {});
    a.dateMMDDYYYYArray(new String[] {"12/25/2020", "02-28-1999"});
    a.dateMMDDYYYYArray(new String[] {"12.31.2049", null});

    a.dateYYYYMMDDArray(new String[] {"2020-12-25", "1999/02/28"});
    a.dateYYYYMMDDArray(new String[] {"2049.12.31", null});
    a.dateYYYYMMDDArray(new String[] {"2020-02-29", "1900-01-13", "2020-12-25"});
    a.dateYYYYMMDDArray(new String[] {});
    a.dateYYYYMMDDArray(new String[] {"2020-12-25", "1999/02/28"});
    a.dateYYYYMMDDArray(new String[] {"2049.12.31", null});

    a.timeOfDayArray(new String[] {"9:05", "23:59"});
    a.timeOfDayArray(new String[] {"00:00", null});
    a.timeOfDayArray(new String[] {"12:30", "17:45", "9:05"});
    a.timeOfDayArray(new String[] {});
    a.timeOfDayArray(new String[] {"9:05", "23:59"});
    a.timeOfDayArray(new String[] {"00:00", null});

    a.timeOfDayWithSecondsArray(new String[] {"9:05:00", "23:59:59"});
    a.timeOfDayWithSecondsArray(new String[] {"00:00:01", null});
    a.timeOfDayWithSecondsArray(new String[] {"12:30:15", "17:45:30", "9:05:00"});
    a.timeOfDayWithSecondsArray(new String[] {});
    a.timeOfDayWithSecondsArray(new String[] {"9:05:00", "23:59:59"});
    a.timeOfDayWithSecondsArray(new String[] {"00:00:01", null});

    a.timeOfDayAMPMArray(new String[] {"1:30 PM", "12:00am"});
    a.timeOfDayAMPMArray(new String[] {"11:59 pm", null});
    a.timeOfDayAMPMArray(new String[] {"9:05 AM", "10:15PM", "1:30 PM"});
    a.timeOfDayAMPMArray(new String[] {});
    a.timeOfDayAMPMArray(new String[] {"1:30 PM", "12:00am"});
    a.timeOfDayAMPMArray(new String[] {"11:59 pm", null});

    a.timestampArray(new String[] {"2020-12-25T13:45:30Z", "2020-02-29T00:00:00.123Z"});
    a.timestampArray(new String[] {"1999-01-31T23:59:59Z", null});
    a.timestampArray(
        new String[] {"2049-12-31T12:00:00.000Z", "1900-01-01T00:00:00Z", "2020-12-25T13:45:30Z"});
    a.timestampArray(new String[] {});
    a.timestampArray(new String[] {"2020-12-25T13:45:30Z", "2020-02-29T00:00:00.123Z"});
    a.timestampArray(new String[] {"1999-01-31T23:59:59Z", null});
  }

  void emptySequence(List<String> lst) {}

  void emptyString(String s) {}

  void stringParameter1(String s) {}

  void stringParameter2(String s) {}

  void urlParameter(String s) {}

  void emailParameter(String s) {}

  void oneNumericValue(String s) {}

  void numericArray(String[] a) {}

  void nullArray(String[] a) {}

  void dateDDMMYYYY(String s) {}

  void dateMMDDYYYY(String s) {}

  void dateYYYYMMDD(String s) {}

  void dateYYYYMMDDOutOfRange(String s) {}

  void timeOfDay(String s) {}

  void timeOfDayWithSeconds(String s) {}

  void timeOfDayAMPM(String s) {}

  void timestamp(String s) {}

  void dateDDMMYYYYArray(String[] a) {}

  void dateMMDDYYYYArray(String[] a) {}

  void dateYYYYMMDDArray(String[] a) {}

  void timeOfDayArray(String[] a) {}

  void timeOfDayWithSecondsArray(String[] a) {}

  void timeOfDayAMPMArray(String[] a) {}

  void timestampArray(String[] a) {}
}
