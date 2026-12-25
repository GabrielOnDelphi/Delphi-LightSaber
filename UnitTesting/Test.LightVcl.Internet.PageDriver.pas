unit Test.LightVcl.Internet.PageDriver;

{=============================================================================================================
   Unit tests for LightVcl.Internet.PageDriver.pas (TPageDriver)

   Only the logic that needs no real browser, no window and no network: JsString, the checks a step makes when it is added, the hooks of the constructor and the destructor, and the ways a step fails without a browser.
   The TEdgeBrowser has no parent, so it gets no window handle and starts no WebView2. No test calls Run.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Winapi.Windows,
  System.SysUtils,
  System.Types,
  System.Classes,
  System.TypInfo,
  System.Contnrs,
  System.Rtti,
  Vcl.ExtCtrls,
  Vcl.Edge,
  LightVcl.Internet.PageDriver;

type
  [TestFixture]
  TTestPageDriver = class
  private
    FBrowser: TEdgeBrowser;
    FDriver : TPageDriver;
    FFailed  : Integer;
    FFailStep: string;
    FFailInfo: string;
    procedure driverFailed(Sender: TPageDriver; const StepName, Info: string);
    function  lastTimeOut: Integer;
    procedure startFirstStep;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { JsString }
    [Test]
    procedure TestJsString_QuotesAndBreaks;

    [Test]
    procedure TestJsString_AboveAscii;

    [Test]
    procedure TestJsString_Empty;

    { The checks when a step is added }
    [Test]
    procedure TestTypeText_BadArguments;

    [Test]
    procedure TestTypeKeys_BadArguments;

    [Test]
    procedure TestMovePointer_BadArguments;

    [Test]
    procedure TestPressPointer_NegativeHold;

    [Test]
    procedure TestWheel_BadArguments;

    [Test]
    procedure TestPressKey_Unknown;

    { A TimeOut of MaxInt plus the waits of the step }
    [Test]
    procedure TestTimeOutMaxInt_NoOverflow;

    [Test]
    procedure TestTimeOut_CoversWaitsAndCalls;

    { Steps that fail without a browser }
    [Test]
    procedure TestStepTimeOut_LateTick;

    [Test]
    procedure TestNavigate_WhileTheWebViewIsMadeAgain;

    [Test]
    procedure TestNavigate_LostOverride;

    [Test]
    procedure TestNavigate_LostDocumentScript;

    [Test]
    procedure TestNavigate_OverrideGivenLate;

    [Test]
    procedure TestNewWebView_ForgetsTheOldOne;

    { Create / Destroy }
    [Test]
    procedure TestCreate_NilBrowser;

    [Test]
    procedure TestDestroy_UnhooksTheBrowser;

    [Test]
    procedure TestNewDriver_IdleAndEmpty;
  end;


implementation


{ The state that a run leaves in the private fields can only be set through RTTI here, because a real run needs a real browser. }
function getField(Obj: TObject; const Name: string): TValue;
var
  Ctx: TRttiContext;
  Field: TRttiField;
begin
  Field:= Ctx.GetType(Obj.ClassType).GetField(Name);
  Assert.IsNotNull(Field, Obj.ClassName + ' has no field ' + Name);
  Result:= Field.GetValue(Obj);
end;


procedure setField(Obj: TObject; const Name: string; const Value: TValue);
var
  Ctx: TRttiContext;
  Field: TRttiField;
begin
  Field:= Ctx.GetType(Obj.ClassType).GetField(Name);
  Assert.IsNotNull(Field, Obj.ClassName + ' has no field ' + Name);
  Field.SetValue(Obj, Value);
end;


{ What TTimer.WndProc does with a WM_TIMER }
procedure fireTimer(Obj: TObject; const Name: string);
var Timer: TTimer;
begin
  Timer:= getField(Obj, Name).AsObject as TTimer;
  Timer.OnTimer(Timer);
end;


procedure TTestPageDriver.Setup;
begin
  FFailed  := 0;
  FFailStep:= '';
  FFailInfo:= '';
  FBrowser:= TEdgeBrowser.Create(NIL);
  FDriver := TPageDriver.Create(FBrowser);
end;


procedure TTestPageDriver.TearDown;
begin
  FreeAndNil(FDriver);    { before the browser: see HOW TO USE in the header of the unit }
  FreeAndNil(FBrowser);
end;


procedure TTestPageDriver.TestJsString_QuotesAndBreaks;
begin
  Assert.AreEqual('"say \"hi\", it''s C:\\x\r\nend"', TPageDriver.JsString('say "hi", it''s C:\x' + #13#10 + 'end'), FALSE);
  Assert.AreEqual('"\t\u0001"', TPageDriver.JsString(#9#1), FALSE);
end;


{ U+2028 and U+2029 end a line in JavaScript before ES2019; an emoji is a surrogate pair }
procedure TTestPageDriver.TestJsString_AboveAscii;
begin
  Assert.AreEqual('"\u2028\u2029"', TPageDriver.JsString(#$2028#$2029), FALSE);
  Assert.AreEqual('"\ud83d\ude00"', TPageDriver.JsString(#$D83D#$DE00), TRUE);   { the case of the hex digits does not matter }
end;


procedure TTestPageDriver.TestJsString_Empty;
begin
  Assert.AreEqual('""', TPageDriver.JsString(''), FALSE);
end;


procedure TTestPageDriver.TestTypeText_BadArguments;
begin
  Assert.WillRaise(procedure begin FDriver.TypeText('#a', ['x', 'y'], [10]); end, EArgumentException, 'two parts, one pause');
  Assert.WillRaise(procedure begin FDriver.TypeText('#a', ['x' + #10 + 'y'], [10]); end, EArgumentException, 'LF inside a part');
  Assert.WillRaise(procedure begin FDriver.TypeText('#a', [#13], [10]); end, EArgumentException, 'a CR');
  Assert.WillRaise(procedure begin FDriver.TypeText('#a', ['x'], [-1]); end, EArgumentException, 'a negative pause');
  Assert.WillNotRaiseAny(procedure begin FDriver.TypeText('#a', ['x', #10, 'y'], [10, 0, 5]); end, 'LF as a part of its own');
end;


procedure TTestPageDriver.TestTypeKeys_BadArguments;
begin
  Assert.WillRaise(procedure begin FDriver.TypeKeys('#a', ['x'], [1, 2], [1]); end, EArgumentException, 'one key, two gaps');
  Assert.WillRaise(procedure begin FDriver.TypeKeys('#a', ['x'], [1], [1, 2]); end, EArgumentException, 'one key, two holds');
  Assert.WillRaise(procedure begin FDriver.TypeKeys('#a', [''], [1], [1]); end, EArgumentException, 'an empty key');
  Assert.WillRaise(procedure begin FDriver.TypeKeys('#a', [#13#10], [1], [1]); end, EArgumentException, 'CR LF as a key');
  Assert.WillRaise(procedure begin FDriver.TypeKeys('#a', ['x'], [-1], [1]); end, EArgumentException, 'a negative gap');
  Assert.WillRaise(procedure begin FDriver.TypeKeys('#a', ['x'], [1], [-1]); end, EArgumentException, 'a negative hold');
  Assert.WillNotRaiseAny(procedure begin FDriver.TypeKeys('#a', ['A', #10, #$D83D#$DE00], [1, 0, 2], [3, 0, 0]); end, 'a capital, an Enter, an emoji');
end;


procedure TTestPageDriver.TestMovePointer_BadArguments;
begin
  Assert.WillRaise(procedure begin FDriver.MovePointer('#a', -1, 500, 0, [10]); end, EArgumentException, 'X below 0');
  Assert.WillRaise(procedure begin FDriver.MovePointer('#a', 500, 1001, 0, [10]); end, EArgumentException, 'Y above 1000');
  Assert.WillRaise(procedure begin FDriver.MovePointer('#a', 500, 500, 0, []); end, EArgumentException, 'no point');
  Assert.WillRaise(procedure begin FDriver.MovePointer('#a', 500, 500, 0, [10, -1]); end, EArgumentException, 'a negative wait');
  Assert.WillNotRaiseAny(procedure begin FDriver.MovePointer('#a', 0, 1000, -200, [10, 0]); end, 'the limits of the range');
end;


procedure TTestPageDriver.TestPressPointer_NegativeHold;
begin
  Assert.WillRaise(procedure begin FDriver.PressPointer('#a', -1); end, EArgumentException, 'a negative hold');
  Assert.WillNotRaiseAny(procedure begin FDriver.PressPointer('#a', 0); end, 'no hold');
end;


procedure TTestPageDriver.TestWheel_BadArguments;
begin
  Assert.WillRaise(procedure begin FDriver.Wheel([100, 100], [10]); end, EArgumentException, 'two deltas, one wait');
  Assert.WillRaise(procedure begin FDriver.Wheel([], []); end, EArgumentException, 'no event');
  Assert.WillRaise(procedure begin FDriver.Wheel([100, 0], [10, 10]); end, EArgumentException, 'a delta of 0');
  Assert.WillRaise(procedure begin FDriver.Wheel([100], [-1]); end, EArgumentException, 'a negative wait');
  Assert.WillNotRaiseAny(procedure begin FDriver.Wheel([100, -50], [10, 0]); end, 'down, then up');
end;


procedure TTestPageDriver.TestPressKey_Unknown;
begin
  Assert.WillRaise(procedure begin FDriver.PressKey('F13'); end, EArgumentException, 'a key the unit does not know');
  Assert.WillNotRaiseAny(procedure begin FDriver.PressKey('enter'); end, 'the case does not matter');
end;


{ The sum of the time-outs overflowed an Integer: EIntOverflow with overflow checks on, a time-out of 1 ms with them off }
procedure TTestPageDriver.TestTimeOutMaxInt_NoOverflow;
begin
  FDriver.TypeText('#a', ['x'], [10], MaxInt);
  Assert.AreEqual(MaxInt, lastTimeOut, 'TypeText');
  FDriver.TypeKeys('#a', ['x'], [10], [10], MaxInt);
  Assert.AreEqual(MaxInt, lastTimeOut, 'TypeKeys');
  FDriver.MovePointer('#a', 500, 500, 0, [10], MaxInt);
  Assert.AreEqual(MaxInt, lastTimeOut, 'MovePointer');
  FDriver.PressPointer('#a', 10, MaxInt);
  Assert.AreEqual(MaxInt, lastTimeOut, 'PressPointer');
  FDriver.Wheel([100], [10], MaxInt);
  Assert.AreEqual(MaxInt, lastTimeOut, 'Wheel');
end;


{ TYPE KEYS in the header of the unit: the TimeOut given + the waits + 20 ms per DevTools call + 16 ms per wait above 0. The sums are made by hand. }
procedure TTestPageDriver.TestTimeOut_CoversWaitsAndCalls;
begin
  FDriver.TypeText('#a', ['x', #10, 'y'], [10, 0, 5], 1000);   { 15 ms, 1+2+1 calls, 2 waits }
  Assert.AreEqual(1127, lastTimeOut, 'TypeText');
  FDriver.TypeKeys('#a', ['a', 'B'], [10, 0], [5, 0], 1000);   { 15 ms, 2+4 calls, 2 waits }
  Assert.AreEqual(1167, lastTimeOut, 'TypeKeys');
  FDriver.MovePointer('#a', 500, 500, 0, [10, 0, 5], 1000);    { 15 ms, 3 calls, 2 waits }
  Assert.AreEqual(1107, lastTimeOut, 'MovePointer');
  FDriver.PressPointer('#a', 50, 1000);                        { 50 ms, 2 calls, 1 wait }
  Assert.AreEqual(1106, lastTimeOut, 'PressPointer');
  FDriver.Wheel([100, -50], [10, 0], 1000);                    { 10 ms, 2 calls, 1 wait }
  Assert.AreEqual(1066, lastTimeOut, 'Wheel');
end;


procedure TTestPageDriver.driverFailed(Sender: TPageDriver; const StepName, Info: string);
begin
  Inc(FFailed);
  FFailStep:= StepName;
  FFailInfo:= Info;
end;


{ The time-out of the step added last }
function TTestPageDriver.lastTimeOut: Integer;
var Steps: TObjectList;
begin
  Steps := getField(FDriver, 'FSteps').AsObject as TObjectList;
  Result:= getField(Steps.Last, 'TimeOut').AsInteger;
end;


{ The state that Run leaves when the browser exists already, and then the tick that starts the first step. Run itself would start a real browser. }
procedure TTestPageDriver.startFirstStep;
var
  Ctx: TRttiContext;
  Action: TRttiField;
begin
  setField(FDriver, 'FBusy' , TRUE);
  setField(FDriver, 'FIndex', -1);
  Action:= Ctx.GetType(TPageDriver).GetField('FDelayAction');
  Assert.IsNotNull(Action, 'TPageDriver has no field FDelayAction');
  Action.SetValue(FDriver, TValue.FromOrdinal(Action.FieldType.Handle, 1));
  Assert.AreEqual('daNextStep', getField(FDriver, 'FDelayAction').ToString);   { TDelayAction is private, so the 1 is checked by its name }

  FDriver.OnFailed:= driverFailed;
  fireTimer(FDriver, 'FDelayTimer');
end;


{ KillTimer leaves a WM_TIMER that is already in the queue, so the step timer can tick after its step has ended }
procedure TTestPageDriver.TestStepTimeOut_LateTick;
begin
  FDriver.PressKey('Enter');
  FDriver.OnFailed:= driverFailed;
  setField(FDriver, 'FIndex', 0);
  setField(FDriver, 'FBusy' , TRUE);

  fireTimer(FDriver, 'FStepTimer');
  Assert.AreEqual(0, FFailed, 'the timer is off, so the step has ended');

  (getField(FDriver, 'FStepTimer').AsObject as TTimer).Enabled:= TRUE;
  fireTimer(FDriver, 'FStepTimer');
  Assert.AreEqual(1, FFailed, 'the timer is on, so the step times out');
  Assert.AreEqual('PressKey Enter', FFailStep);
end;


{ TCustomEdgeBrowser.CreateWnd closes the WebView and makes a new one. Until that one is ready the browser has none, but the driver still holds the flag of the old one.
  The Navigate step must fail then, not call a method of a NIL interface. }
procedure TTestPageDriver.TestNavigate_WhileTheWebViewIsMadeAgain;
begin
  FDriver.Navigate('https://example.com/');
  setField(FDriver, 'FNavHooked', TRUE);
  startFirstStep;
  Assert.AreEqual(1, FFailed, 'OnFailed calls');
  Assert.AreEqual('Navigate https://example.com/', FFailStep);
  Assert.Contains(FFailInfo, 'no WebView', FALSE);
  Assert.IsFalse(FDriver.Busy, 'the run has ended');
end;


{ The new WebView has no override, and only Run sends it: a queue that still runs must not open a page with the browser's own identity }
procedure TTestPageDriver.TestNavigate_LostOverride;
begin
  FDriver.UserAgentOverride:= '{"userAgent":"x"}';
  FDriver.Navigate('https://example.com/');
  setField(FDriver, 'FBusy', TRUE);
  FBrowser.OnCreateWebViewCompleted(FBrowser, S_OK);   { the new WebView arrives while the queue runs }
  startFirstStep;
  Assert.AreEqual(1, FFailed, 'OnFailed calls');
  Assert.Contains(FFailInfo, 'made again', FALSE);
end;


procedure TTestPageDriver.TestNavigate_LostDocumentScript;
begin
  FDriver.DocumentScript:= 'var a=1;';
  FDriver.Navigate('https://example.com/');
  setField(FDriver, 'FBusy', TRUE);
  FBrowser.OnCreateWebViewCompleted(FBrowser, S_OK);
  startFirstStep;
  Assert.AreEqual(1, FFailed, 'OnFailed calls');
  Assert.Contains(FFailInfo, 'made again', FALSE);
end;


{ USER AGENT OVERRIDE in the header of the unit: an override given while the queue runs waits for the next Run. It must not fail the queue.
  The step still fails here, because this browser has no WebView, but for that reason only. }
procedure TTestPageDriver.TestNavigate_OverrideGivenLate;
begin
  FDriver.Navigate('https://example.com/');
  FDriver.UserAgentOverride:= '{"userAgent":"x"}';
  startFirstStep;
  Assert.AreEqual(1, FFailed, 'OnFailed calls');
  Assert.Contains(FFailInfo, 'no WebView', FALSE);
end;


procedure TTestPageDriver.TestNewWebView_ForgetsTheOldOne;
begin
  setField(FDriver, 'FNavHooked', TRUE);
  setField(FDriver, 'FAttachOn' , TRUE);
  setField(FDriver, 'FUaSent'   , '{"userAgent":"x"}');
  setField(FDriver, 'FDocSent'  , 'var a=1;');

  FBrowser.OnCreateWebViewCompleted(FBrowser, E_FAIL);
  Assert.IsTrue(getField(FDriver, 'FNavHooked').AsBoolean, 'a failure announces no new WebView');

  FBrowser.OnCreateWebViewCompleted(FBrowser, S_OK);
  Assert.IsFalse(getField(FDriver, 'FNavHooked').AsBoolean, 'FNavHooked');
  Assert.IsFalse(getField(FDriver, 'FAttachOn').AsBoolean, 'FAttachOn');
  Assert.AreEqual('', getField(FDriver, 'FUaSent').AsString, 'FUaSent');
  Assert.AreEqual('', getField(FDriver, 'FDocSent').AsString, 'FDocSent');
end;


{ The destructor runs after the assertion of the constructor. It read a list that did not exist yet, and its access violation hid the assertion. }
procedure TTestPageDriver.TestCreate_NilBrowser;
begin
  Assert.WillRaise(
    procedure
    var Driver: TPageDriver;
    begin
      Driver:= TPageDriver.Create(NIL);
      FreeAndNil(Driver);
    end, EAssertionFailed, 'a driver without a browser');
end;


procedure TTestPageDriver.TestDestroy_UnhooksTheBrowser;
begin
  Assert.IsTrue(Assigned(FBrowser.OnCreateWebViewCompleted), 'OnCreateWebViewCompleted is not hooked');
  FreeAndNil(FDriver);
  Assert.IsFalse(Assigned(FBrowser.OnCreateWebViewCompleted), 'OnCreateWebViewCompleted still points at the freed driver');
end;


procedure TTestPageDriver.TestNewDriver_IdleAndEmpty;
begin
  Assert.IsFalse(FDriver.Busy, 'a new driver is busy');
  Assert.AreEqual('', FDriver.ResultOf('no such step'));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestPageDriver);

end.
