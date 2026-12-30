unit Test.LightCore.VersionText;

{=============================================================================================================
   2026.12.29
   Unit tests for LightCore.VersionText.pas
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  LightCore.VersionText;

type
  [TestFixture]
  TTestVersionText = class
  public
    [Test]
    procedure TestTryParseVersion_FourParts;

    [Test]
    procedure TestTryParseVersion_StopsAtSuffix;

    [Test]
    procedure TestTryParseVersion_NoVersion_False;

    [Test]
    procedure TestTryParseVersion_LargeNumbers;

    [Test]
    procedure TestCompareVersionParts_MissingPartIsZero;

    [Test]
    procedure TestCompareVersionParts_NumbersNotText;

    [Test]
    procedure TestVersionBelow;

    [Test]
    procedure TestShortVersion;
  end;

implementation


procedure checkParts(CONST Text: string; CONST Expected: TArray<Integer>);
VAR
  Parts: TArray<Integer>;
  i: Integer;
begin
  Assert.IsTrue(TryParseVersion(Text, Parts), Text);
  Assert.AreEqual(Integer(Length(Expected)), Integer(Length(Parts)), 'the number of parts of '+ Text);
  for i:= 0 to High(Expected) do
    Assert.AreEqual(Expected[i], Parts[i], 'part '+ IntToStr(i)+ ' of '+ Text);
end;


function compare(CONST A, B: string): Integer;
VAR PartsA, PartsB: TArray<Integer>;
begin
  Assert.IsTrue(TryParseVersion(A, PartsA), A);
  Assert.IsTrue(TryParseVersion(B, PartsB), B);
  Result:= CompareVersionParts(PartsA, PartsB);
end;


procedure TTestVersionText.TestTryParseVersion_FourParts;
begin
  checkParts('3.8.0.12', [3, 8, 0, 12]);
  checkParts('7', [7]);
end;


procedure TTestVersionText.TestTryParseVersion_StopsAtSuffix;
begin
  checkParts('1.16+beta.5', [1, 16]);
  checkParts('2.0 (test) 9', [2, 0]);
  checkParts('2.', [2]);
  checkParts('2..5', [2]);
end;


procedure TTestVersionText.TestTryParseVersion_NoVersion_False;
VAR Parts: TArray<Integer>;
begin
  Assert.IsFalse(TryParseVersion('', Parts));
  Assert.IsFalse(TryParseVersion('v2', Parts));
  Assert.IsFalse(TryParseVersion('.5', Parts));
end;


procedure TTestVersionText.TestTryParseVersion_LargeNumbers;
VAR Parts: TArray<Integer>;
begin
  checkParts('999999999', [999999999]);
  Assert.IsFalse(TryParseVersion('9999999999', Parts), 'an Integer cannot hold it: no exception');
  Assert.IsFalse(TryParseVersion('1.99999999999999', Parts));
end;


procedure TTestVersionText.TestCompareVersionParts_MissingPartIsZero;
begin
  Assert.AreEqual(0, compare('3.1.2', '3.1.2.0'));
  Assert.IsTrue(compare('3.8.0', '3.8.0.1') < 0, '3.8.0 is older than 3.8.0.1');
  Assert.IsTrue(compare('3.8.0.1', '3.8.0') > 0, '3.8.0.1 is newer than 3.8.0');
end;


procedure TTestVersionText.TestCompareVersionParts_NumbersNotText;
begin
  Assert.IsTrue(compare('1.16', '1.9') > 0, '1.16 is newer than 1.9');
  Assert.IsTrue(compare('2.0', '1.99') > 0, 'the first part decides');
end;


procedure TTestVersionText.TestVersionBelow;
begin
  Assert.IsTrue (VersionBelow('1.16+beta.5', '1.17'));
  Assert.IsFalse(VersionBelow('1.16+beta.5', '1.16'), 'equal');
  Assert.IsFalse(VersionBelow('1.18', '1.17'));
  Assert.IsFalse(VersionBelow('3.8.0.0', ''),  'no minimum');
  Assert.IsFalse(VersionBelow('unknown', '1.0'), 'no version');
end;


procedure TTestVersionText.TestShortVersion;
begin
  Assert.AreEqual('3.8.0',     ShortVersion('3.8.0.0'));
  Assert.AreEqual('3.8.0.5',   ShortVersion('3.8.0.5'));
  Assert.AreEqual('3.8.0',     ShortVersion('3.8.0'));
  Assert.AreEqual('3.8.0.0+x', ShortVersion('3.8.0.0+x'), 'the suffix stays');
  Assert.AreEqual('',          ShortVersion(''));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestVersionText);

end.
