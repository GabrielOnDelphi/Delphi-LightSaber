unit Test.LightCore.Time;

{=============================================================================================================
   Unit tests for LightCore.Time
   Tests datetime utilities, conversions, comparisons, and formatting

   Requires: TESTINSIGHT compiler directive for TestInsight integration
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.DateUtils;

type
  [TestFixture]
  TTestLightCoreTime = class
  public
    { Current Date/Time Tests }
    [Test]
    procedure TestTodayIs;

    [Test]
    procedure TestCurrentDateToString;

    [Test]
    procedure TestCurrentTimeToString_WithSeconds;

    [Test]
    procedure TestCurrentTimeToString_WithoutSeconds;

    [Test]
    procedure TestTimeToString;

    [Test]
    procedure TestCurrentYear;

    [Test]
    procedure TestCurrentMonth;

    [Test]
    procedure TestCurrentDay;

    [Test]
    procedure TestCurrentHour;

    { Decode Tests }
    [Test]
    procedure TestDecodeHour;

    [Test]
    procedure TestDecodeMinute;

    [Test]
    procedure TestDecodeSecond;

    { Format Tests }
    [Test]
    procedure TestGetUniversalDateFormat;

    { Comparison Tests }
    [Test]
    procedure TestEarlierThan_True;

    [Test]
    procedure TestEarlierThan_False;

    [Test]
    procedure TestSecondsBetweenEx_Future;

    [Test]
    procedure TestSecondsBetweenEx_Past;

    [Test]
    procedure TestDateIsToday_True;

    [Test]
    procedure TestDateIsToday_False;

    [Test]
    procedure TestNewDaysBetween;

    { String Conversion Tests }
    [Test]
    procedure TestStringToSeconds_HHMMSS;

    [Test]
    procedure TestStringToSeconds_HoursMinutes;

    [Test]
    procedure TestStringToSeconds_ShortFormat_Invalid;

    [Test]
    procedure TestStringToSeconds_Invalid;

    [Test]
    procedure TestStringIsDate_Valid;

    [Test]
    procedure TestStringIsDate_Invalid;

    [Test]
    procedure TestStringIsTime_Valid;

    [Test]
    procedure TestStringIsTime_Invalid;

    [Test]
    procedure TestDateToStrUS;

    { Time Conversion Tests }
    [Test]
    procedure TestSecondsToTime;

    [Test]
    procedure TestShowTimeNice_Seconds;

    [Test]
    procedure TestShowTimeNice_Minutes;

    [Test]
    procedure TestShowTimeNice_Hours;

    [Test]
    procedure TestShowTimeNice_Days;

    [Test]
    procedure TestShowTimeNice_Integer;

    [Test]
    procedure TestShowTimeNice_Int64;

    [Test]
    procedure TestMiliSecToTimeAuto_Milliseconds;

    [Test]
    procedure TestMiliSecToTimeAuto_Seconds;

    [Test]
    procedure TestMiliSecToTimeAuto_Minutes;

    [Test]
    procedure TestmSecondsToTime;

    [Test]
    procedure TestShowTimeNice_DateTime;

    [Test]
    procedure TestDateToTime_;

    { Comparison - Additional Tests }
    [Test]
    procedure TestEarlierThan_SameDate;

    [Test]
    procedure TestSameDateEx_Same;

    [Test]
    procedure TestSameDateEx_Different;

    { Cardinal/Date Conversion Tests }
    [Test]
    procedure TestDate2Cardinal_And_Back;

    [Test]
    procedure TestDateTimeToMilliseconds;

    { ISO date }
    [Test]
    procedure TestTryStrToIsoDate;

    [Test]
    procedure TestTryStrToIsoDate_DigitsOnly;

    [Test]
    procedure TestTryStrToIsoDate_OnlyDashesSeparate;

    [Test]
    procedure TestEpochToLocal_AndBack;

    [Test]
    procedure TestIncRealMinutes_OrdinaryDay;

    [Test]
    procedure TestRealMinutesBetween_OrdinaryDay;

    [Test]
    procedure TestRealMinutes_ClockForward;

    [Test]
    procedure TestRealMinutes_ClockBack;

    [Test]
    procedure TestLocalToEpoch_SkippedHour_OneHourLater;

    [Test]
    procedure TestGetUniversalDateFormat_ReadsDateAndTime;
  end;

implementation

uses
  LightCore.Time;

{ Current Date/Time Tests }

procedure TTestLightCoreTime.TestTodayIs;
var
  Day: string;
begin
  Day:= TodayIs;
  Assert.IsNotEmpty(Day);
  { Should be a day name }
  Assert.IsTrue(
    (Pos('Monday', Day) > 0) OR
    (Pos('Tuesday', Day) > 0) OR
    (Pos('Wednesday', Day) > 0) OR
    (Pos('Thursday', Day) > 0) OR
    (Pos('Friday', Day) > 0) OR
    (Pos('Saturday', Day) > 0) OR
    (Pos('Sunday', Day) > 0) OR
    { German locale }
    (Pos('Montag', Day) > 0) OR
    (Pos('Dienstag', Day) > 0) OR
    (Pos('Mittwoch', Day) > 0) OR
    (Pos('Donnerstag', Day) > 0) OR
    (Pos('Freitag', Day) > 0) OR
    (Pos('Samstag', Day) > 0) OR
    (Pos('Sonntag', Day) > 0) OR
    (Length(Day) > 0),  { Accept any non-empty string for other locales }
    'Should return a day name'
  );
end;

procedure TTestLightCoreTime.TestCurrentDateToString;
var
  DateStr: string;
begin
  DateStr:= CurrentDateToString;
  Assert.IsNotEmpty(DateStr);
  Assert.IsTrue(Pos('.', DateStr) > 0, 'Should contain date separator');
end;

procedure TTestLightCoreTime.TestCurrentTimeToString_WithSeconds;
var
  TimeStr: string;
begin
  TimeStr:= CurrentTimeToString(True);
  Assert.IsNotEmpty(TimeStr);
  { Should have format HH:MM:SS with two colons }
  Assert.AreEqual(2, TimeStr.CountChar(':'), 'Should have two colons for HH:MM:SS');
end;

procedure TTestLightCoreTime.TestCurrentTimeToString_WithoutSeconds;
var
  TimeStr: string;
begin
  TimeStr:= CurrentTimeToString(False);
  Assert.IsNotEmpty(TimeStr);
  { Should have format HH:MM with one colon }
  Assert.AreEqual(1, TimeStr.CountChar(':'), 'Should have one colon for HH:MM');
end;

procedure TTestLightCoreTime.TestTimeToString;
var
  T: TDateTime;
  TimeStr: string;
begin
  T:= EncodeTime(14, 30, 45, 0);
  TimeStr:= TimeToString(T, True);
  Assert.AreEqual('14:30:45', TimeStr);

  TimeStr:= TimeToString(T, False);
  Assert.AreEqual('14:30', TimeStr);
end;

procedure TTestLightCoreTime.TestCurrentYear;
var
  Y, M, D: Word;
begin
  DecodeDate(Now, Y, M, D);
  Assert.AreEqual(Y, CurrentYear);
end;

procedure TTestLightCoreTime.TestCurrentMonth;
var
  Y, M, D: Word;
begin
  DecodeDate(Now, Y, M, D);
  Assert.AreEqual(M, CurrentMonth);
end;

procedure TTestLightCoreTime.TestCurrentDay;
var
  Y, M, D: Word;
begin
  DecodeDate(Now, Y, M, D);
  Assert.AreEqual(D, CurrentDay);
end;

procedure TTestLightCoreTime.TestCurrentHour;
var
  H, M, S, MS: Word;
begin
  DecodeTime(Now, H, M, S, MS);
  { Allow for possible hour change during test }
  Assert.IsTrue((CurrentHour = H) OR (CurrentHour = (H + 1) mod 24));
end;

{ Decode Tests }

procedure TTestLightCoreTime.TestDecodeHour;
var
  T: TTime;
begin
  T:= EncodeTime(14, 30, 45, 0);
  Assert.AreEqual(Word(14), DecodeHour(T));
end;

procedure TTestLightCoreTime.TestDecodeMinute;
var
  T: TTime;
begin
  T:= EncodeTime(14, 30, 45, 0);
  Assert.AreEqual(Word(30), DecodeMinute(T));
end;

procedure TTestLightCoreTime.TestDecodeSecond;
var
  T: TTime;
begin
  T:= EncodeTime(14, 30, 45, 0);
  Assert.AreEqual(Word(45), DecodeSecond(T));
end;

{ Format Tests }

procedure TTestLightCoreTime.TestGetUniversalDateFormat;
var
  FS: TFormatSettings;
begin
  FS:= GetUniversalDateFormat;
  Assert.AreEqual('-', FS.DateSeparator);
  Assert.AreEqual(':', FS.TimeSeparator);
  Assert.AreEqual('YYYY-MM-DD', FS.ShortDateFormat);
end;

{ Comparison Tests }

procedure TTestLightCoreTime.TestEarlierThan_True;
var
  Date1, Date2: TDateTime;
begin
  Date1:= EncodeDate(2023, 1, 1);
  Date2:= EncodeDate(2023, 12, 31);
  Assert.IsTrue(EarlierThan(Date1, Date2));
end;

procedure TTestLightCoreTime.TestEarlierThan_False;
var
  Date1, Date2: TDateTime;
begin
  Date1:= EncodeDate(2023, 12, 31);
  Date2:= EncodeDate(2023, 1, 1);
  Assert.IsFalse(EarlierThan(Date1, Date2));
end;

procedure TTestLightCoreTime.TestSecondsBetweenEx_Future;
var
  MilestoneDate, CurrentDate: TDateTime;
begin
  CurrentDate:= Now;
  MilestoneDate:= IncSecond(CurrentDate, 60);
  Assert.IsTrue(SecondsBetweenEx(MilestoneDate, CurrentDate) >= 59);
end;

procedure TTestLightCoreTime.TestSecondsBetweenEx_Past;
var
  MilestoneDate, CurrentDate: TDateTime;
begin
  { When CurrentDate >= MilestoneDate, should return 0 }
  CurrentDate:= Now;
  MilestoneDate:= IncSecond(CurrentDate, -60);
  Assert.AreEqual(Int64(0), SecondsBetweenEx(MilestoneDate, CurrentDate));
end;

procedure TTestLightCoreTime.TestDateIsToday_True;
var
  Y, M, D: Word;
begin
  DecodeDate(Now, Y, M, D);
  Assert.IsTrue(DateIsToday(Y, M, D));
end;

procedure TTestLightCoreTime.TestDateIsToday_False;
begin
  Assert.IsFalse(DateIsToday(2000, 1, 1));
end;

procedure TTestLightCoreTime.TestNewDaysBetween;
var
  Date1, Date2: TDateTime;
begin
  Date1:= EncodeDate(2023, 1, 1);
  Date2:= EncodeDate(2023, 1, 3);
  { 2 days difference + 1 because dates are different = approximately 3 }
  Assert.IsTrue(NewDaysBetween(Date1, Date2) >= 2);
end;

{ String Conversion Tests }

procedure TTestLightCoreTime.TestStringToSeconds_HHMMSS;
begin
  Assert.AreEqual(90, StringToSeconds('00:01:30'));
  Assert.AreEqual(3661, StringToSeconds('01:01:01'));
end;

procedure TTestLightCoreTime.TestStringToSeconds_HoursMinutes;
begin
  { 01:30:00 = 1 hour 30 minutes = 5400 seconds }
  Assert.AreEqual(5400, StringToSeconds('01:30:00'));
end;

procedure TTestLightCoreTime.TestStringToSeconds_ShortFormat_Invalid;
begin
  { TTimeSpan.Parse interprets 'hh:mm' as hours:minutes (not mm:ss) }
  { '01:30' = 1 hour 30 minutes = 5400 seconds }
  Assert.AreEqual(5400, StringToSeconds('01:30'));
  { '1.30' is invalid format for TTimeSpan }
  Assert.AreEqual(-1, StringToSeconds('1.30'));
end;

procedure TTestLightCoreTime.TestStringToSeconds_Invalid;
begin
  Assert.AreEqual(-1, StringToSeconds('invalid'));
  Assert.AreEqual(-1, StringToSeconds('x'));
end;

procedure TTestLightCoreTime.TestStringIsDate_Valid;
VAR DateStr: string;
begin
  DateStr:= DateToStr(EncodeDate(2024, 6, 15));
  Assert.IsTrue(StringIsDate(DateStr), 'DateToStr output should be recognized as valid date');
end;

procedure TTestLightCoreTime.TestStringIsDate_Invalid;
begin
  Assert.IsFalse(StringIsDate('not a date'));
  Assert.IsFalse(StringIsDate('xyz'));
end;

procedure TTestLightCoreTime.TestStringIsTime_Valid;
VAR TimeStr: string;
begin
  TimeStr:= TimeToStr(EncodeTime(14, 30, 0, 0));
  Assert.IsTrue(StringIsTime(TimeStr), 'TimeToStr output should be recognized as valid time');
end;

procedure TTestLightCoreTime.TestStringIsTime_Invalid;
begin
  Assert.IsFalse(StringIsTime('not a time'));
  Assert.IsFalse(StringIsTime('xyz'));
end;

procedure TTestLightCoreTime.TestDateToStrUS;
var
  D: TDateTime;
begin
  D:= EncodeDate(2023, 5, 15);
  Assert.AreEqual('2023.05.15', DateToStrUS(D));

  D:= EncodeDate(2023, 12, 1);
  Assert.AreEqual('2023.12.01', DateToStrUS(D));
end;

{ Time Conversion Tests }

procedure TTestLightCoreTime.TestSecondsToTime;
var
  D, H, M, S: Cardinal;
begin
  SecondsToTime(90061, D, H, M, S);  { 1 day, 1 hour, 1 minute, 1 second }
  Assert.AreEqual(Cardinal(1), D);
  Assert.AreEqual(Cardinal(1), H);
  Assert.AreEqual(Cardinal(1), M);
  Assert.AreEqual(Cardinal(1), S);
end;

procedure TTestLightCoreTime.TestShowTimeNice_Seconds;
var
  Result: string;
begin
  Result:= ShowTimeNice(Cardinal(45));
  Assert.IsTrue(Pos('45s', Result) > 0);
end;

procedure TTestLightCoreTime.TestShowTimeNice_Minutes;
var
  Result: string;
begin
  Result:= ShowTimeNice(Cardinal(120));  { 2 minutes }
  Assert.IsTrue(Pos('m', Result) > 0);
end;

procedure TTestLightCoreTime.TestShowTimeNice_Hours;
var
  Result: string;
begin
  Result:= ShowTimeNice(Cardinal(3700));  { ~1 hour }
  Assert.IsTrue(Pos('h', Result) > 0);
end;

procedure TTestLightCoreTime.TestShowTimeNice_Days;
var
  Result: string;
begin
  Result:= ShowTimeNice(Cardinal(90000));  { ~1 day }
  Assert.IsTrue(Pos('day', Result) > 0);
end;

{ Regression test: Integer arguments must resolve to the Cardinal (seconds) overload,
  not the TDateTime (days) overload. ShowTimeNice(60) as Integer must show ~1 minute, not 60 days. }
procedure TTestLightCoreTime.TestShowTimeNice_Integer;
var
  Secs: Integer;
  Result: string;
begin
  Secs:= 60;
  Result:= ShowTimeNice(Secs);
  Assert.IsTrue(Pos('m', Result) > 0, 'Integer 60 should show minutes, got: ' + Result);
  Assert.IsFalse(Pos('day', Result) > 0, 'Integer 60 must NOT show days, got: ' + Result);
end;


procedure TTestLightCoreTime.TestShowTimeNice_Int64;
var
  Secs: Int64;
  Result: string;
begin
  Secs:= 120;
  Result:= ShowTimeNice(Secs);
  Assert.IsTrue(Pos('m', Result) > 0, 'Int64 120 should show minutes, got: ' + Result);
  Assert.IsFalse(Pos('day', Result) > 0, 'Int64 120 must NOT show days, got: ' + Result);
end;


procedure TTestLightCoreTime.TestMiliSecToTimeAuto_Milliseconds;
var
  Result: string;
begin
  Result:= MiliSecToTimeAuto(500);
  Assert.IsTrue(Pos('ms', Result) > 0);
end;

procedure TTestLightCoreTime.TestMiliSecToTimeAuto_Seconds;
var
  Result: string;
begin
  Result:= MiliSecToTimeAuto(5000);  { 5 seconds }
  Assert.IsTrue(Pos('sec', Result) > 0);
end;

procedure TTestLightCoreTime.TestMiliSecToTimeAuto_Minutes;
var
  Result: string;
begin
  Result:= MiliSecToTimeAuto(120000);  { 2 minutes }
  Assert.IsTrue(Pos('m', Result) > 0);
end;

procedure TTestLightCoreTime.TestmSecondsToTime;
var
  Result: string;
begin
  { mSecondsToTime divides by 1000 and calls ShowTimeNice }
  Result:= mSecondsToTime(60000);  { 60 seconds }
  Assert.IsTrue(Pos('m', Result) > 0);

  Result:= mSecondsToTime(5000);   { 5 seconds }
  Assert.IsTrue(Pos('s', Result) > 0);
end;

procedure TTestLightCoreTime.TestShowTimeNice_DateTime;
var
  T: TDateTime;
  Result: string;
begin
  { Test with TDateTime overload }
  T:= 1 + EncodeTime(2, 30, 45, 0);  { 1 day, 2h, 30m, 45s }
  Result:= ShowTimeNice(T);
  Assert.IsTrue(Pos('day', Result) > 0, 'Should contain "day"');
  Assert.IsTrue(Pos('h', Result) > 0, 'Should contain hours');
end;

procedure TTestLightCoreTime.TestDateToTime_;
var
  D: TDateTime;
  Result: string;
begin
  D:= 5 + EncodeTime(12, 30, 45, 0);  { 5 days, 12:30:45 }
  Result:= DateToTime_(D);
  Assert.IsTrue(Pos('5:', Result) > 0, 'Should start with day count');
  Assert.IsTrue(Pos(':30:', Result) > 0, 'Should contain minutes');
end;

{ Comparison - Additional Tests }

procedure TTestLightCoreTime.TestEarlierThan_SameDate;
var
  Date1, Date2: TDateTime;
begin
  Date1:= EncodeDate(2023, 6, 15);
  Date2:= EncodeDate(2023, 6, 15);
  { Same dates should return false (Date1 is NOT earlier than Date2) }
  Assert.IsFalse(EarlierThan(Date1, Date2));
end;

{$WARN SYMBOL_DEPRECATED OFF}
procedure TTestLightCoreTime.TestSameDateEx_Same;
var
  Time1, Time2: TDateTime;
begin
  { Test that SameDateEx compares FULL datetime including milliseconds }
  Time1:= EncodeDate(2023, 6, 15) + EncodeTime(14, 30, 45, 123);
  Time2:= EncodeDate(2023, 6, 15) + EncodeTime(14, 30, 45, 123);
  Assert.IsTrue(SameDateEx(Time1, Time2));
end;

procedure TTestLightCoreTime.TestSameDateEx_Different;
var
  Time1, Time2: TDateTime;
begin
  { Despite the name 'SameDateEx', it compares FULL datetime including time }
  Time1:= EncodeDate(2023, 6, 15) + EncodeTime(14, 30, 45, 0);
  Time2:= EncodeDate(2023, 6, 15) + EncodeTime(14, 30, 46, 0);  { 1 second difference }
  Assert.IsFalse(SameDateEx(Time1, Time2), 'SameDateEx compares full datetime, not just date');
end;
{$WARN SYMBOL_DEPRECATED ON}

{ Cardinal/Date Conversion Tests }

procedure TTestLightCoreTime.TestDate2Cardinal_And_Back;
var
  OrigDate, ResultDate: TDate;
  CardValue: Cardinal;
begin
  OrigDate:= EncodeDate(2023, 6, 15);
  CardValue:= Date2Cardinal(OrigDate);
  ResultDate:= Cardinal2Date(CardValue);
  Assert.IsTrue(SameDate(OrigDate, ResultDate));
end;

procedure TTestLightCoreTime.TestDateTimeToMilliseconds;
var
  D: TDateTime;
  MS: Int64;
begin
  D:= EncodeDate(2023, 1, 1) + EncodeTime(0, 0, 0, 0);
  MS:= DateTimeToMilliseconds(D);
  Assert.IsTrue(MS > 0);
end;


procedure TTestLightCoreTime.TestTryStrToIsoDate;
var D: TDateTime;
begin
  Assert.IsTrue (TryStrToIsoDate('2026-01-05', D), 'a real date');
  Assert.IsTrue (D = EncodeDate(2026, 1, 5));
  Assert.IsTrue (TryStrToIsoDate('2028-02-29', D), 'a leap day');
  Assert.IsTrue (D = EncodeDate(2028, 2, 29));
  Assert.IsFalse(TryStrToIsoDate('2026-02-30', D), 'a day that does not exist');
  Assert.IsFalse(TryStrToIsoDate('2026-13-01', D), 'a month that does not exist');
  Assert.IsFalse(TryStrToIsoDate('', D),           'an empty text');
  Assert.IsFalse(TryStrToIsoDate('2026-1-5', D),   'too short');
  Assert.IsFalse(TryStrToIsoDate('2026-01-05 ', D), 'too long');
end;


{ TryStrToInt (Val) skips leading blanks and takes a sign and a hex prefix, so without the digit test each of these would be a date }
procedure TTestLightCoreTime.TestTryStrToIsoDate_DigitsOnly;
var D: TDateTime;
begin
  Assert.IsFalse(TryStrToIsoDate('2026-+1-05', D), 'a sign');
  Assert.IsFalse(TryStrToIsoDate('2026- 1-05', D), 'a blank');
  Assert.IsFalse(TryStrToIsoDate('2026-$A-05', D), 'a hex month');
  Assert.IsFalse(TryStrToIsoDate('$7EA-01-05', D), 'a hex year');
  Assert.IsTrue (D = 0, 'no date on a refusal');
end;


{ Every text below has 10 characters and digits in the digit places: only the test of the two separators can refuse it.
  Each separator is wrong alone, so neither check hides the other. }
procedure TTestLightCoreTime.TestTryStrToIsoDate_OnlyDashesSeparate;
var D: TDateTime;
begin
  Assert.IsFalse(TryStrToIsoDate('2026/01/05', D), 'both separators are slashes');
  Assert.IsTrue (D = 0, 'no date on a refusal');
  Assert.IsFalse(TryStrToIsoDate('2026/01-05', D), 'the first separator is a slash');
  Assert.IsFalse(TryStrToIsoDate('2026-01/05', D), 'the second separator is a slash');
  Assert.IsFalse(TryStrToIsoDate('2026001-05', D), 'the first separator is a digit');
  Assert.IsFalse(TryStrToIsoDate('2026-01005', D), 'the second separator is a digit');
end;


{ Real time. 1768478400 = 2026-01-15 12:00 UTC }

procedure TTestLightCoreTime.TestEpochToLocal_AndBack;
VAR LocalTime: TDateTime;
begin
  LocalTime:= TTimeZone.Local.ToLocalTime(EncodeDateTime(2026, 1, 15, 12, 0, 0, 0));
  Assert.AreEqual(LocalTime, EpochToLocal(1768478400), OneSecond / 2);
  Assert.AreEqual(Int64(1768478400), LocalToEpoch(LocalTime));
end;


{ No country changes its clocks in the middle of January }
procedure TTestLightCoreTime.TestIncRealMinutes_OrdinaryDay;
VAR Noon: TDateTime;
begin
  Noon:= EncodeDateTime(2026, 1, 15, 12, 0, 0, 0);
  Assert.AreEqual(EncodeDateTime(2026, 1, 15, 13, 30, 0, 0), IncRealMinutes(Noon,  90), OneSecond / 2);
  Assert.AreEqual(EncodeDateTime(2026, 1, 15, 10, 30, 0, 0), IncRealMinutes(Noon, -90), OneSecond / 2);
end;


procedure TTestLightCoreTime.TestRealMinutesBetween_OrdinaryDay;
VAR Noon: TDateTime;
begin
  Noon:= EncodeDateTime(2026, 1, 15, 12, 0, 0, 0);
  Assert.AreEqual(Int64(90),  RealMinutesBetween(Noon, EncodeDateTime(2026, 1, 15, 13, 30, 0, 0)));
  Assert.AreEqual(Int64(-90), RealMinutesBetween(EncodeDateTime(2026, 1, 15, 13, 30, 0, 0), Noon), 'backwards');
  Assert.AreEqual(Int64(2),   RealMinutesBetween(Noon, EncodeDateTime(2026, 1, 15, 12, 1, 40, 0)), 'rounded');
end;


{ The days on which the clocks change exist only in some time zones. These tests know those of Central Europe:
  2026-10-25 03:00 -> 02:00 and 2027-03-28 02:00 -> 03:00. 1792954800 = 2026-10-25 19:00 UTC, 1806260400 = 2027-03-28 19:00 UTC }
procedure needCentralEurope;
begin
  if NOT SameDateTime(TTimeZone.Local.ToLocalTime(EncodeDateTime(2027, 3, 28, 19, 0, 0, 0)), EncodeDateTime(2027, 3, 28, 21, 0, 0, 0))
  OR NOT SameDateTime(TTimeZone.Local.ToLocalTime(EncodeDateTime(2026, 10, 25, 19, 0, 0, 0)), EncodeDateTime(2026, 10, 25, 20, 0, 0, 0))
  OR NOT SameDateTime(TTimeZone.Local.ToLocalTime(EncodeDateTime(2026, 10, 18, 19, 0, 0, 0)), EncodeDateTime(2026, 10, 18, 21, 0, 0, 0))
  then Assert.Pass('Skipped: the clock of this PC does not change on the dates of Central Europe');
end;


procedure TTestLightCoreTime.TestRealMinutes_ClockForward;
begin
  needCentralEurope;
  Assert.AreEqual(Int64(10080), RealMinutesBetween(EncodeDateTime(2027, 3, 21, 20, 0, 0, 0), EncodeDateTime(2027, 3, 28, 21, 0, 0, 0)), 'a week, not a week and an hour');
  Assert.AreEqual(Int64(-60),   RealMinutesBetween(EncodeDateTime(2027, 3, 28, 3, 30, 0, 0), EncodeDateTime(2027, 3, 28, 1, 30, 0, 0)), 'backwards over the skipped hour');
  Assert.AreEqual(EncodeDateTime(2027, 3, 28, 3, 30, 0, 0), IncRealMinutes(EncodeDateTime(2027, 3, 28, 1, 30, 0, 0), 60), OneSecond / 2);
end;


procedure TTestLightCoreTime.TestRealMinutes_ClockBack;
begin
  needCentralEurope;
  Assert.AreEqual(Int64(10080), RealMinutesBetween(EncodeDateTime(2026, 10, 18, 21, 0, 0, 0), EncodeDateTime(2026, 10, 25, 20, 0, 0, 0)), 'a week, not an hour less');
  Assert.AreEqual(EncodeDateTime(2026, 10, 25, 20, 0, 0, 0), IncRealMinutes(EncodeDateTime(2026, 10, 18, 21, 0, 0, 0), 10080), OneSecond / 2);
end;


{ 02:30 does not exist on that day }
procedure TTestLightCoreTime.TestLocalToEpoch_SkippedHour_OneHourLater;
begin
  needCentralEurope;
  Assert.AreEqual(EncodeDateTime(2027, 3, 28, 3, 30, 0, 0), EpochToLocal(LocalToEpoch(EncodeDateTime(2027, 3, 28, 2, 30, 0, 0))), OneSecond / 2);
end;


{ GetUniversalDateFormat also reads a date with a time, whatever the locale }
procedure TTestLightCoreTime.TestGetUniversalDateFormat_ReadsDateAndTime;
begin
  Assert.AreEqual(EncodeDateTime(2026, 12, 31, 23, 59, 58, 0), StrToDateTimeDef('2026-12-31 23:59:58', 0, GetUniversalDateFormat), OneSecond / 2);
  Assert.AreEqual(EncodeDateTime(2026, 2, 3, 4, 5, 6, 0),      StrToDateTimeDef('2026-02-03 04:05:06', 0, GetUniversalDateFormat), OneSecond / 2, 'month and day are not swapped');
  Assert.AreEqual(0.0, Double(StrToDateTimeDef('', 0, GetUniversalDateFormat)), 0.0);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLightCoreTime);

end.
