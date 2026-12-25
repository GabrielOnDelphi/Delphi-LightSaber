unit Test.LightVcl.Internet.Browser;

{=============================================================================================================
   Unit tests for LightVcl.Internet.Browser.pas (TWebPageReader)

   Only the logic that needs no real browser, no window and no network: the two class functions that build the script and decode its result, the hooks of the constructor and the destructor, and the end of a job by a timer.
   The TEdgeBrowser has no parent, so it gets no window handle and starts no WebView2.
   The expected scripts are written out by hand. They are never built with the code under test.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Winapi.Windows,
  System.SysUtils,
  System.Rtti,
  Vcl.ExtCtrls,
  Vcl.Edge,
  LightVcl.Internet.Browser;

type
  [TestFixture]
  TTestWebPageReader = class
  private
    FReader : TWebPageReader;   { only the tests that end a job }
    FFailed : Integer;
    FOutcome: TPageOutcome;
    FInfo   : string;
    procedure freeInHandler(Sender: TObject; Outcome: TPageOutcome; const Info: string);
    procedure countFailed  (Sender: TObject; Outcome: TPageOutcome; const Info: string);
    procedure rememberNotFound;
  public
    { BuildExtractScript }
    [Test]
    procedure TestBuildScript_NoSelectorReadsBody;

    [Test]
    procedure TestBuildScript_DoubleQuotesInSelector;

    [Test]
    procedure TestBuildScript_BackslashInSelector;

    [Test]
    procedure TestBuildScript_LineSeparatorInSelector;

    [Test]
    procedure TestBuildScript_DoubleQuotesInExtraStrip;

    [Test]
    procedure TestBuildScript_KeepsForms;

    [Test]
    procedure TestBuildScript_ChecksTheSelectorFirst;

    { UnwrapEnvelope }
    [Test]
    procedure TestUnwrap_StringWithEscapes;

    [Test]
    procedure TestUnwrap_Empty;

    [Test]
    procedure TestUnwrap_ObjectStaysJson;

    [Test]
    procedure TestUnwrap_NullStaysNull;

    [Test]
    procedure TestUnwrap_NotJson;

    { Create / Destroy }
    [Test]
    procedure TestCreate_NilBrowser;

    [Test]
    procedure TestDestroy_UnhooksTheBrowser;

    { The end of a job }
    [Test]
    procedure TestFail_HandlerFreesTheReader;

    [Test]
    procedure TestGuard_LateTickAfterTheJob;

    { A WebView that Vcl.Edge made again }
    [Test]
    procedure TestNewWebView_ForgetsTheOldHook;
  end;


implementation


{ The state that a job leaves in the private fields can only be set through RTTI here, because a real job needs a real browser. }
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


procedure TTestWebPageReader.TestBuildScript_NoSelectorReadsBody;
var Script: string;
begin
  Script:= TWebPageReader.BuildExtractScript('', '');
  Assert.Contains(Script, 'var root = document.body;', FALSE);
  Assert.DoesNotContain(Script, 'document.querySelector(', FALSE);
end;


{ A raw double quote ended the JavaScript string early, so the script did not parse. }
procedure TTestWebPageReader.TestBuildScript_DoubleQuotesInSelector;
begin
  Assert.Contains(TWebPageReader.BuildExtractScript('div[data-testid="post"]', ''),
                  'var root = (document.querySelector("div[data-testid=\"post\"]") || document.body);', FALSE);
end;


{ CSS writes the class "a:b" as .a\:b. The backslash must reach querySelector, so JavaScript needs two. }
procedure TTestWebPageReader.TestBuildScript_BackslashInSelector;
begin
  Assert.Contains(TWebPageReader.BuildExtractScript('.a\:b', ''), 'document.querySelector(".a\\:b")', FALSE);
end;


procedure TTestWebPageReader.TestBuildScript_LineSeparatorInSelector;
var Script: string;
begin
  Script:= TWebPageReader.BuildExtractScript('p' + #$2028 + 'q', '');
  Assert.Contains(Script, 'document.querySelector("p\u2028q")', FALSE);
  Assert.AreEqual(0, Pos(#$2028, Script), 'a raw line separator is left in the script');
end;


procedure TTestWebPageReader.TestBuildScript_DoubleQuotesInExtraStrip;
begin
  Assert.Contains(TWebPageReader.BuildExtractScript('', 'a[rel="next"]'), ',a[rel=\"next\"]");', FALSE);
end;


{ old.reddit.com wraps every comment body in a form: see DefaultStripSelectors }
procedure TTestWebPageReader.TestBuildScript_KeepsForms;
var Script: string;
begin
  Script:= TWebPageReader.BuildExtractScript('', '.side');
  Assert.Contains(Script, 'document.querySelectorAll("script,style,', FALSE);
  Assert.Contains(Script, ',.side");', FALSE);
  Assert.DoesNotContain(Script, 'form', FALSE);
end;


{ A selector that is not valid must come back as an error of its own, before the script changes the page. An error message must never look like page text }
procedure TTestWebPageReader.TestBuildScript_ChecksTheSelectorFirst;
var
  Script: string;
  CheckPos, StripPos: Integer;
begin
  Script:= TWebPageReader.BuildExtractScript('div[[', '');
  CheckPos:= Pos('try{ document.querySelector("div[["); } catch(e) { return "[TWebPageReader.BadSelector]" + e.message; }', Script);
  StripPos:= Pos('document.querySelectorAll(', Script);
  Assert.IsTrue(CheckPos > 0, 'The script does not check the selector');
  Assert.IsTrue(CheckPos < StripPos, 'The check must come before the page is changed');
  Assert.DoesNotContain(Script, '[extractor error]', FALSE);
  Assert.DoesNotContain(TWebPageReader.BuildExtractScript('', ''), '[TWebPageReader.BadSelector]', FALSE);
end;


procedure TTestWebPageReader.TestUnwrap_StringWithEscapes;
begin
  Assert.AreEqual('say "hi"' + #10 + 'C:\x' + #$2028 + #$D83D#$DE00,
                  TWebPageReader.UnwrapEnvelope('"say \"hi\"\nC:\\x\u2028\ud83d\ude00"'), FALSE);
end;


procedure TTestWebPageReader.TestUnwrap_Empty;
begin
  Assert.AreEqual('', TWebPageReader.UnwrapEnvelope(''));
  Assert.AreEqual('', TWebPageReader.UnwrapEnvelope('  '));
  Assert.AreEqual('', TWebPageReader.UnwrapEnvelope('""'));
end;


procedure TTestWebPageReader.TestUnwrap_ObjectStaysJson;
begin
  Assert.AreEqual('{"a":1,"b":["x","y"]}', TWebPageReader.UnwrapEnvelope('{"a":1,"b":["x","y"]}'), FALSE);
end;


{ TPageDriver.RunScript stores this text for a script that returns undefined: see ISOLATED WORLD in the header of LightVcl.Internet.PageDriver }
procedure TTestWebPageReader.TestUnwrap_NullStaysNull;
begin
  Assert.AreEqual('null', TWebPageReader.UnwrapEnvelope('null'), FALSE);
end;


procedure TTestWebPageReader.TestUnwrap_NotJson;
begin
  Assert.AreEqual('plain text', TWebPageReader.UnwrapEnvelope('plain text'), FALSE);
end;


procedure TTestWebPageReader.TestCreate_NilBrowser;
begin
  Assert.WillRaise(
    procedure
    var Reader: TWebPageReader;
    begin
      Reader:= TWebPageReader.Create(NIL);
      FreeAndNil(Reader);
    end, EAssertionFailed, 'a reader without a browser');
end;


procedure TTestWebPageReader.TestDestroy_UnhooksTheBrowser;
var
  Browser: TEdgeBrowser;
  Reader: TWebPageReader;
begin
  Browser:= TEdgeBrowser.Create(NIL);
  try
    Reader:= TWebPageReader.Create(Browser);
    try
      Assert.IsTrue(Assigned(Browser.OnCreateWebViewCompleted), 'OnCreateWebViewCompleted is not hooked');
      Assert.IsTrue(Assigned(Browser.OnNavigationStarting), 'OnNavigationStarting is not hooked');
      Assert.IsFalse(Assigned(Browser.OnExecuteScript), 'the reader must not take the answers to scripts of other code');
      Assert.IsFalse(Reader.Busy, 'a new reader is busy');
    finally
      FreeAndNil(Reader);
    end;

    Assert.IsFalse(Assigned(Browser.OnCreateWebViewCompleted), 'OnCreateWebViewCompleted still points at the freed reader');
    Assert.IsFalse(Assigned(Browser.OnNavigationStarting), 'OnNavigationStarting still points at the freed reader');
  finally
    FreeAndNil(Browser);
  end;
end;


procedure TTestWebPageReader.freeInHandler(Sender: TObject; Outcome: TPageOutcome; const Info: string);
begin
  Inc(FFailed);
  FreeAndNil(FReader);
  FInfo:= Info;   { read AFTER the reader is gone }
end;


procedure TTestWebPageReader.countFailed(Sender: TObject; Outcome: TPageOutcome; const Info: string);
begin
  Inc(FFailed);
  FOutcome:= Outcome;
end;


{ A running job that remembers a 404. The text is made at run time, and in a routine of its own, so afterwards the field of the reader holds the only reference to it. }
procedure TTestWebPageReader.rememberNotFound;
begin
  setField(FReader, 'FLastNavError', 'HTTP ' + IntToStr(404) + ' Not Found');
  setField(FReader, 'FBusy', TRUE);
end;


{ GraceFire hands the field FLastNavError to OnFailed. A handler that frees the reader, or calls ReadPage, releases that string while it still reads it.
  FastMM4 in FullDebugMode overwrites freed memory, so the text of a released string is lost. }
procedure TTestWebPageReader.TestFail_HandlerFreesTheReader;
var Browser: TEdgeBrowser;
begin
  FFailed:= 0;
  FInfo  := '';
  Browser:= TEdgeBrowser.Create(NIL);
  try
    FReader:= TWebPageReader.Create(Browser);
    try
      FReader.OnFailed:= freeInHandler;
      rememberNotFound;
      fireTimer(FReader, 'FGraceTimer');
      Assert.AreEqual(1, FFailed, 'OnFailed calls');
      Assert.AreEqual('HTTP 404 Not Found', FInfo, FALSE);
    finally
      FreeAndNil(FReader);   { NIL already when the handler ran }
    end;
  finally
    FreeAndNil(Browser);
  end;
end;


{ KillTimer leaves a WM_TIMER that is already in the queue, so the guard timer can tick after the job had its one event }
procedure TTestWebPageReader.TestGuard_LateTickAfterTheJob;
var Browser: TEdgeBrowser;
begin
  FFailed := 0;
  FOutcome:= poOK;
  Browser := TEdgeBrowser.Create(NIL);
  try
    FReader:= TWebPageReader.Create(Browser);
    try
      FReader.OnFailed:= countFailed;
      fireTimer(FReader, 'FGuardTimer');
      Assert.AreEqual(0, FFailed, 'no job runs, so no event');

      setField(FReader, 'FBusy', TRUE);
      fireTimer(FReader, 'FGuardTimer');
      Assert.AreEqual(1, FFailed, 'a job runs, so the tick ends it');
      Assert.IsTrue(FOutcome = poTimeout, 'the outcome is not poTimeout');
      Assert.IsFalse(FReader.Busy, 'the job has ended');
    finally
      FreeAndNil(FReader);
    end;
  finally
    FreeAndNil(Browser);
  end;
end;


{ TCustomEdgeBrowser.CreateWnd makes a new WebView when the window handle is recreated. The handler registered in the old one is gone. }
procedure TTestWebPageReader.TestNewWebView_ForgetsTheOldHook;
var Browser: TEdgeBrowser;
begin
  Browser:= TEdgeBrowser.Create(NIL);
  try
    FReader:= TWebPageReader.Create(Browser);
    try
      setField(FReader, 'FNavHooked', TRUE);
      Browser.OnCreateWebViewCompleted(Browser, E_FAIL);
      Assert.IsTrue(getField(FReader, 'FNavHooked').AsBoolean, 'a failure announces no new WebView');
      Browser.OnCreateWebViewCompleted(Browser, S_OK);
      Assert.IsFalse(getField(FReader, 'FNavHooked').AsBoolean, 'the new WebView has no handler of this reader yet');
    finally
      FreeAndNil(FReader);
    end;
  finally
    FreeAndNil(Browser);
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestWebPageReader);

end.
