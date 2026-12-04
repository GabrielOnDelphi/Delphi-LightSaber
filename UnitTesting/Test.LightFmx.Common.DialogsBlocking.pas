unit Test.LightFmx.Common.DialogsBlocking;

{=============================================================================================================
   2026.12.04
   Unit tests for LightFmx.Common.DialogsBlocking.pas

   The routines of that unit show a modal dialog that waits for a click.
   With TAppDataCore.Unattended = TRUE they must return at once, without a dialog.
   A failing test here does not fail: it HANGS, because the dialog waits for a click that never comes.
   So run this fixture with a time limit.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Diagnostics;

type
  [TestFixture]
  TTestFmxDialogsBlocking = class
  private
    FOldUnattended: Boolean;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestMessageYesNo_Unattended_ReturnsFalseAtOnce;
    [Test]
    procedure TestMessageInfo_Unattended_ReturnsAtOnce;
    [Test]
    procedure TestMessageError_Where_Unattended_ReturnsAtOnce;
  end;

implementation

uses
  LightCore.AppData,
  LightFmx.Common.DialogsBlocking;

CONST
  MaxMs = 2000;   { A dialog that nobody clicks never returns, so any return in this time means no dialog was shown }


procedure TTestFmxDialogsBlocking.Setup;
begin
  FOldUnattended:= TAppDataCore.Unattended;
  TAppDataCore.Unattended:= TRUE;
end;


procedure TTestFmxDialogsBlocking.TearDown;
begin
  TAppDataCore.Unattended:= FOldUnattended;
end;


procedure TTestFmxDialogsBlocking.TestMessageYesNo_Unattended_ReturnsFalseAtOnce;
begin
  VAR Watch:= TStopwatch.StartNew;
  VAR Answer:= MessageYesNo('Delete everything?', 'Test');
  Assert.IsFalse(Answer, 'Unattended must give the safe answer No');
  Assert.IsTrue(Watch.ElapsedMilliseconds < MaxMs, 'MessageYesNo took '+ IntToStr(Watch.ElapsedMilliseconds)+ ' ms');
end;


procedure TTestFmxDialogsBlocking.TestMessageInfo_Unattended_ReturnsAtOnce;
begin
  VAR Watch:= TStopwatch.StartNew;
  MessageInfo('Info text', 'Test');
  Assert.IsTrue(Watch.ElapsedMilliseconds < MaxMs, 'MessageInfo took '+ IntToStr(Watch.ElapsedMilliseconds)+ ' ms');
end;


procedure TTestFmxDialogsBlocking.TestMessageError_Where_Unattended_ReturnsAtOnce;
begin
  VAR Watch:= TStopwatch.StartNew;
  MessageError('Error text', 'SomeRoutine', '');
  Assert.IsTrue(Watch.ElapsedMilliseconds < MaxMs, 'MessageError took '+ IntToStr(Watch.ElapsedMilliseconds)+ ' ms');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFmxDialogsBlocking);

end.
