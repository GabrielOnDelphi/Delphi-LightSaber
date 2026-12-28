unit Test.LightVcl.Common.Clipboard;

{=============================================================================================================
   Unit tests for LightVcl.Common.Clipboard.pas
   Tests clipboard string operations with retry logic.

   Includes TestInsight support: define TESTINSIGHT in project options.

   THESE TESTS WRITE TO THE CLIPBOARD OF THE USER, so they never run by accident.
     They run only when the command line asks for their category:
       Tests_LightVcl.Common.exe --include:Clipboard
     In any other run (no filter, or a name filter such as --run:Test.LightVcl.Common) this unit does not register its fixtures.
     A category alone would not be enough: DUnitX reads it only for --include and --exclude, never for --run
     (TDUnitXFilterBuilder.BuildFilter in c:\Delphi\Delphi 13\source\DunitX\DUnitX.FilterBuilder.pas).

   Setup saves the text of the clipboard and TearDown puts it back.
     Only text can be saved. When the clipboard holds something else (a picture, files), or cannot be read, Setup raises before the test writes anything.
     A text comes back as plain text: its fonts and colors are lost.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework, WinApi.Windows,
  System.SysUtils, System.Classes, Vcl.ClipBrd,
  LightVcl.Common.Clipboard;

const
  ClipboardCategory = 'Clipboard';

type
  [TestFixture]
  [Category(ClipboardCategory)]
  TTestClipboard = class
  private
    FSaved: Boolean;                 { TRUE = Setup saved the clipboard, so TearDown may write to it }
    FSavedClipboardText: string;     { '' = the clipboard was empty }
    FMonitor  : TClipboardMonitor;
    FFireCount: Integer;
    procedure SaveClipboard;
    procedure RestoreClipboard;
    { Helper functions with retry logic for clipboard access }
    procedure SetClipboardText(const Text: string);
    function  GetClipboardText: string;
    procedure ClearClipboard;
    procedure SetClipboardBitmap;
    { TClipboardMonitor helpers }
    procedure MonitorChanged(Sender: TObject);
    procedure MonitorChangedThatWrites(Sender: TObject);
    procedure PumpMessages(TimeoutMs: Cardinal);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { StringToClipboard Tests }
    [Test]
    procedure TestStringToClipboard_BasicWrite;

    [Test]
    procedure TestStringToClipboard_EmptyString;

    [Test]
    procedure TestStringToClipboard_LongString;

    [Test]
    procedure TestStringToClipboard_UnicodeString;

    [Test]
    procedure TestStringToClipboard_SpecialChars;

    [Test]
    procedure TestStringToClipboard_ReturnsTrue;

    [Test]
    procedure TestStringToClipboard_MultilineText;

    { StringFromClipboard Tests }
    [Test]
    procedure TestStringFromClipboard_BasicRead;

    [Test]
    procedure TestStringFromClipboard_EmptyClipboard;

    [Test]
    procedure TestStringFromClipboard_UnicodeRead;

    [Test]
    procedure TestStringFromClipboard_ReturnsEmptyWhenNoText;

    [Test]
    procedure TestStringFromClipboard_PreservesLineEndings;

    { StringFromClipboardTSL Tests }
    [Test]
    procedure TestStringFromClipboardTSL_BasicRead;

    [Test]
    procedure TestStringFromClipboardTSL_ReturnsNilWhenEmpty;

    [Test]
    procedure TestStringFromClipboardTSL_MultipleLines;

    [Test]
    procedure TestStringFromClipboardTSL_SingleLine;

    [Test]
    procedure TestStringFromClipboardTSL_CallerMustFree;

    { Round-trip Tests }
    [Test]
    procedure TestRoundTrip_SimpleString;

    [Test]
    procedure TestRoundTrip_Unicode;

    [Test]
    procedure TestRoundTrip_Multiline;

    { Parameter Validation Tests }
    [Test]
    procedure TestStringToClipboard_ZeroRetries;

    [Test]
    procedure TestStringFromClipboard_ZeroTimeout;

    { TClipboardMonitor Tests }
    [Test]
    procedure TestMonitor_RegistersOnOwnWindow;

    [Test]
    procedure TestMonitor_FiresOnClipboardChange;

    [Test]
    procedure TestMonitor_DebounceCollapsesBurst;

    [Test]
    procedure TestMonitor_InactiveDoesNotFire;

    [Test]
    procedure TestMonitor_HandlerWriteEchoesOnce;

    [Test]
    procedure TestMonitor_SecondInstanceWorks;
  end;


  { A clipboard that another program holds open, for ever. It never opens the clipboard of Windows }
  TBusyClipboard = class(TClipboard)
  public
    OpenCount: Integer;
    LastOpen : Cardinal;    { GetTickCount of the last try }
    procedure Open; override;
  end;


  { Has no Setup and no TearDown, and changes nothing on the clipboard of the user.
    The name must not start with TTestClipboard: --run would then run this fixture together with that one }
  [TestFixture]
  [Category(ClipboardCategory)]
  TTestBusyClipboard = class
  public
    [Test]
    procedure TestStringFromClipboard_KeepsTheTimeLimit;
  end;

implementation

uses
  System.StrUtils,
  Vcl.Graphics;


{ TRUE when the command line has --include:Clipboard (or the short form -i:Clipboard) }
function clipboardTestsWanted: Boolean;
VAR
  i: Integer;
  Param: string;
begin
  Result:= FALSE;
  for i:= 1 to ParamCount do
    begin
      Param:= ParamStr(i).TrimLeft(['-', '/']);
      if (StartsText('include:', Param) OR StartsText('i:', Param))
      AND ContainsText(Param, ClipboardCategory)
      then EXIT(TRUE);
    end;
end;


{ Helper functions with retry logic to avoid 'Access is denied' errors }

procedure TTestClipboard.SetClipboardText(const Text: string);
var
  Retries: Integer;
begin
  for Retries:= 1 to 10 do
    TRY
      Clipboard.AsText:= Text;
      EXIT;
    except
      on E: Exception do
        if Retries = 10
        then raise
        else Sleep(50);
    END;
end;


function TTestClipboard.GetClipboardText: string;
var
  Retries: Integer;
begin
  Result:= '';
  for Retries:= 1 to 10 do
    TRY
      Result:= Clipboard.AsText;
      EXIT;
    except
      on E: Exception do
        if Retries = 10
        then raise
        else Sleep(50);
    END;
end;


procedure TTestClipboard.ClearClipboard;
var
  Retries: Integer;
begin
  for Retries:= 1 to 10 do
    TRY
      Clipboard.Clear;
      EXIT;
    except
      on E: Exception do
        if Retries = 10
        then raise
        else Sleep(50);
    END;
end;


{ Puts a 4x4 bitmap on the clipboard: content of a non-text format only }
procedure TTestClipboard.SetClipboardBitmap;
var
  Retries: Integer;
  Bitmap: Vcl.Graphics.TBitmap;
begin
  Bitmap:= Vcl.Graphics.TBitmap.Create;
  TRY
    Bitmap.SetSize(4, 4);
    for Retries:= 1 to 10 do
      TRY
        Clipboard.Assign(Bitmap);
        EXIT;
      except
        on E: Exception do
          if Retries = 10
          then raise
          else Sleep(50);
      END;
  FINALLY
    FreeAndNil(Bitmap);
  END;
end;


{ Raises when the content could not be put back later. DUnitX then does not run the test. }
procedure TTestClipboard.SaveClipboard;
VAR FormatCount: Integer;
begin
  FSaved:= FALSE;
  FSavedClipboardText:= '';

  SetLastError(ERROR_SUCCESS);
  FormatCount:= CountClipboardFormats;      { 0 = empty, or the call failed }
  if (FormatCount = 0) AND (GetLastError <> ERROR_SUCCESS)
  then RaiseLastOSError;

  if FormatCount > 0 then
    begin
      if NOT Clipboard.HasFormat(CF_UNICODETEXT)
      then raise Exception.Create('The clipboard holds something that is not text, and this test could not put it back. Test not run.');

      FSavedClipboardText:= GetClipboardText;      { Raises when it cannot open the clipboard }
      if FSavedClipboardText = ''                  { TClipboard.GetAsText also returns '' when Windows gives it no data }
      then raise Exception.Create('The text on the clipboard could not be read. Test not run.');
    end;

  FSaved:= TRUE;
end;


{ Writes nothing when Setup saved nothing. A failure is not hidden: the test then ends with an error. }
procedure TTestClipboard.RestoreClipboard;
begin
  if NOT FSaved then EXIT;
  FSaved:= FALSE;

  if FSavedClipboardText = ''
  then ClearClipboard
  else SetClipboardText(FSavedClipboardText);
end;


procedure TTestClipboard.Setup;
begin
  Assert.IsTrue(clipboardTestsWanted, 'The clipboard tests run only with --include:Clipboard');   { Second lock, see the initialization }
  SaveClipboard;
end;


procedure TTestClipboard.TearDown;
begin
  RestoreClipboard;
end;


{ StringToClipboard Tests }

procedure TTestClipboard.TestStringToClipboard_BasicWrite;
var
  Success: Boolean;
begin
  Success:= StringToClipboard('Test String');

  Assert.IsTrue(Success, 'StringToClipboard should return True on success');
  Assert.AreEqual('Test String', GetClipboardText, 'Clipboard should contain written text');
end;


procedure TTestClipboard.TestStringToClipboard_EmptyString;
var
  Success: Boolean;
begin
  { A text on the clipboard first, so that '' afterwards can only come from the write }
  SetClipboardText('Text before the empty write');

  Success:= StringToClipboard('');

  Assert.IsTrue(Success, 'Should succeed with empty string');
  { TClipboard.SetAsText writes an empty string as a CF_UNICODETEXT that holds only the #0 (c:\Delphi\Delphi 13\source\vcl\Vcl.Clipbrd.pas:379) }
  Assert.IsTrue(Clipboard.HasFormat(CF_UNICODETEXT), 'An empty text is still a text on the clipboard');
  Assert.AreEqual('', GetClipboardText, 'Clipboard should be empty');
end;


procedure TTestClipboard.TestStringToClipboard_LongString;
var
  LongStr: string;
  Success: Boolean;
begin
  LongStr:= StringOfChar('X', 100000);  { 100K characters }
  Success:= StringToClipboard(LongStr);

  Assert.IsTrue(Success, 'Should handle long strings');
  Assert.AreEqual(Length(LongStr), Length(GetClipboardText), 'Clipboard should preserve length');
end;


procedure TTestClipboard.TestStringToClipboard_UnicodeString;
var
  Success: Boolean;
  UnicodeStr: string;
begin
  UnicodeStr:= 'Hello '#$4E16#$754C;  { "Hello World" with Chinese characters for "world" }
  Success:= StringToClipboard(UnicodeStr);

  Assert.IsTrue(Success, 'Should handle Unicode');
  Assert.AreEqual(UnicodeStr, GetClipboardText, 'Unicode should be preserved');
end;


procedure TTestClipboard.TestStringToClipboard_SpecialChars;
var
  Success: Boolean;
  SpecialStr: string;
begin
  SpecialStr:= 'Tab:'#9' CR:'#13' LF:'#10' Null:'#0;
  Success:= StringToClipboard(SpecialStr);

  Assert.IsTrue(Success, 'Should handle special characters');
  { The control characters come back unchanged. TClipboard.GetAsText reads the text as a PChar
    (c:\Delphi\Delphi 13\source\vcl\Vcl.Clipbrd.pas:358), so the #0 ends it }
  Assert.AreEqual('Tab:'#9' CR:'#13' LF:'#10' Null:', GetClipboardText, 'Tab, CR and LF must survive; the text ends at the #0');
end;


procedure TTestClipboard.TestStringToClipboard_ReturnsTrue;
var
  Result: Boolean;
begin
  ClearClipboard;

  { One attempt is enough when nobody else holds the clipboard }
  Result:= StringToClipboard('Test', 1);

  Assert.IsTrue(Result, 'Should return True when clipboard write succeeds');
  Assert.AreEqual('Test', GetClipboardText, 'TRUE must mean the text is on the clipboard');
end;


procedure TTestClipboard.TestStringToClipboard_MultilineText;
var
  Success: Boolean;
  MultilineStr: string;
begin
  MultilineStr:= 'Line 1' + sLineBreak + 'Line 2' + sLineBreak + 'Line 3';
  Success:= StringToClipboard(MultilineStr);

  Assert.IsTrue(Success, 'Should handle multiline text');
  Assert.AreEqual(MultilineStr, GetClipboardText, 'Multiline text should be preserved');
end;


{ StringFromClipboard Tests }

procedure TTestClipboard.TestStringFromClipboard_BasicRead;
var
  ReadText: string;
begin
  SetClipboardText('Test Read');

  ReadText:= StringFromClipboard;

  Assert.AreEqual('Test Read', ReadText, 'Should read clipboard text correctly');
end;


procedure TTestClipboard.TestStringFromClipboard_EmptyClipboard;
var
  ReadText: string;
begin
  ClearClipboard;

  ReadText:= StringFromClipboard;

  Assert.AreEqual('', ReadText, 'Should return empty string when clipboard is clear');
end;


procedure TTestClipboard.TestStringFromClipboard_UnicodeRead;
var
  ReadText, UnicodeStr: string;
begin
  UnicodeStr:= #$00C0#$00C1#$00C2#$00C3;  { Latin capital letters with diacritics }
  SetClipboardText(UnicodeStr);

  ReadText:= StringFromClipboard;

  Assert.AreEqual(UnicodeStr, ReadText, 'Should preserve Unicode characters');
end;


{ Unlike TestStringFromClipboard_EmptyClipboard, the clipboard is not empty here: it holds a bitmap and no text }
procedure TTestClipboard.TestStringFromClipboard_ReturnsEmptyWhenNoText;
var
  ReadText: string;
begin
  SetClipboardBitmap;
  Assert.IsTrue(Clipboard.HasFormat(CF_BITMAP), 'Precondition: a bitmap is on the clipboard');
  Assert.IsFalse(Clipboard.HasFormat(CF_UNICODETEXT), 'Precondition: no text is on the clipboard');

  ReadText:= StringFromClipboard;

  Assert.AreEqual('', ReadText, 'Should return empty string when no text format available');
  Assert.IsTrue(Clipboard.HasFormat(CF_BITMAP), 'Reading must leave the bitmap on the clipboard');
end;


procedure TTestClipboard.TestStringFromClipboard_PreservesLineEndings;
var
  ReadText, OriginalStr: string;
begin
  OriginalStr:= 'First' + sLineBreak + 'Second';
  SetClipboardText(OriginalStr);

  ReadText:= StringFromClipboard;

  Assert.AreEqual(OriginalStr, ReadText, 'Line endings should be preserved');
end;


{ StringFromClipboardTSL Tests }

procedure TTestClipboard.TestStringFromClipboardTSL_BasicRead;
var
  TSL: TStringList;
begin
  SetClipboardText('Line 1');

  TSL:= StringFromClipboardTSL;
  TRY
    Assert.IsNotNull(TSL, 'Should return TStringList when clipboard has text');
    Assert.AreEqual(1, TSL.Count, 'Should have one line');
    Assert.AreEqual('Line 1', TSL[0], 'Content should match');
  FINALLY
    FreeAndNil(TSL);
  END;
end;


procedure TTestClipboard.TestStringFromClipboardTSL_ReturnsNilWhenEmpty;
var
  TSL: TStringList;
begin
  ClearClipboard;

  TSL:= StringFromClipboardTSL;

  Assert.IsNull(TSL, 'Should return NIL when clipboard is empty');
end;


procedure TTestClipboard.TestStringFromClipboardTSL_MultipleLines;
var
  TSL: TStringList;
begin
  SetClipboardText('Alpha' + sLineBreak + 'Beta' + sLineBreak + 'Gamma');

  TSL:= StringFromClipboardTSL;
  TRY
    Assert.IsNotNull(TSL, 'Should return TStringList');
    Assert.AreEqual(3, TSL.Count, 'Should have three lines');
    Assert.AreEqual('Alpha', TSL[0], 'First line should match');
    Assert.AreEqual('Beta', TSL[1], 'Second line should match');
    Assert.AreEqual('Gamma', TSL[2], 'Third line should match');
  FINALLY
    FreeAndNil(TSL);
  END;
end;


procedure TTestClipboard.TestStringFromClipboardTSL_SingleLine;
var
  TSL: TStringList;
begin
  SetClipboardText('SingleLineNoBreak');

  TSL:= StringFromClipboardTSL;
  TRY
    Assert.IsNotNull(TSL, 'Should return TStringList');
    Assert.AreEqual(1, TSL.Count, 'Should have exactly one line');
  FINALLY
    FreeAndNil(TSL);
  END;
end;


{ "Caller must free" means every call hands over a NEW list that nothing else holds. A leak shows in the FastMM log. }
procedure TTestClipboard.TestStringFromClipboardTSL_CallerMustFree;
var
  TSL1, TSL2: TStringList;
begin
  SetClipboardText('Test');

  TSL1:= StringFromClipboardTSL;
  TSL2:= StringFromClipboardTSL;
  TRY
    Assert.IsNotNull(TSL1, 'Should allocate TStringList');
    Assert.IsNotNull(TSL2, 'Should allocate TStringList');
    Assert.AreNotSame(TSL1, TSL2, 'Each call must create its own list');

    TSL1.Add('changed by the caller');
    Assert.AreEqual(1, TSL2.Count, 'A change to one list must not reach the other');
    Assert.AreEqual('Test', TSL2[0], 'Content of the second list');
  FINALLY
    FreeAndNil(TSL1);
    FreeAndNil(TSL2);
  END;
end;


{ Round-trip Tests }

procedure TTestClipboard.TestRoundTrip_SimpleString;
var
  Original, Retrieved: string;
begin
  Original:= 'Round trip test';

  StringToClipboard(Original);
  Retrieved:= StringFromClipboard;

  Assert.AreEqual(Original, Retrieved, 'Round-trip should preserve content');
end;


procedure TTestClipboard.TestRoundTrip_Unicode;
var
  Original, Retrieved: string;
begin
  Original:= #$0041#$00C0#$0100#$0410;  { Latin A, Latin A-grave, Latin A-macron, Cyrillic A }

  StringToClipboard(Original);
  Retrieved:= StringFromClipboard;

  Assert.AreEqual(Original, Retrieved, 'Unicode round-trip should preserve all characters');
end;


procedure TTestClipboard.TestRoundTrip_Multiline;
var
  Original, Retrieved: string;
begin
  Original:= 'Line1' + sLineBreak + 'Line2' + sLineBreak + 'Line3';

  StringToClipboard(Original);
  Retrieved:= StringFromClipboard;

  Assert.AreEqual(Original, Retrieved, 'Multiline round-trip should preserve all lines');
end;


{ Parameter Validation Tests }

procedure TTestClipboard.TestStringToClipboard_ZeroRetries;
begin
  { With MaxRetries=0, the loop condition is RetryCount >= MaxRetries = 0 >= 0 = TRUE,
    so it should still try once (Inc happens before check) }
  ClearClipboard;
  Assert.IsTrue(StringToClipboard('ZeroRetries text', 0), 'StringToClipboard must still write once with MaxRetries = 0');
  Assert.AreEqual('ZeroRetries text', GetClipboardText, 'The text written with MaxRetries = 0 must be on the clipboard');
end;


procedure TTestClipboard.TestStringFromClipboard_ZeroTimeout;
begin
  SetClipboardText('ZeroTimeout text');

  { With MaxWaitTime=0 the REPEAT loop still reads once }
  Assert.AreEqual('ZeroTimeout text', StringFromClipboard(0), 'StringFromClipboard must still read once with MaxWaitTime = 0');
end;


{-------------------------------------------------------------------------------------------------------------
   TClipboardMonitor
-------------------------------------------------------------------------------------------------------------}

{ Drains this thread message queue for TimeoutMs milliseconds.
  Deliberately NOT Application.ProcessMessages: it is banned by CLAUDE.md, and a DUnitX test EXE is
  not running a VCL message loop anyway. WM_CLIPBOARDUPDATE is POSTED, so it only ever reaches
  TClipboardMonitor.WndProc if we dispatch it ourselves. }
procedure TTestClipboard.PumpMessages(TimeoutMs: Cardinal);
VAR
   StartTime: Cardinal;
   Msg: TMsg;
begin
  StartTime:= GetTickCount;
  REPEAT
    while PeekMessage(Msg, 0, 0, 0, PM_REMOVE) DO
      begin
        TranslateMessage(Msg);
        DispatchMessage(Msg);
      end;
    Sleep(5);
  UNTIL GetTickCount - StartTime > TimeoutMs;
end;


procedure TTestClipboard.MonitorChanged(Sender: TObject);
begin
  Inc(FFireCount);
end;


{ A handler that writes to the clipboard. Writes only ONCE, so the echo terminates - see
  TestMonitor_HandlerWriteEchoesOnce. The count cap is a safety net: if the echo ever became a real
  loop, this stops the test EXE from hanging instead of failing. }
procedure TTestClipboard.MonitorChangedThatWrites(Sender: TObject);
begin
  Inc(FFireCount);
  if FFireCount = 1
  then SetClipboardText('echo from inside the handler');
end;


procedure TTestClipboard.TestMonitor_RegistersOnOwnWindow;
begin
  FMonitor:= TClipboardMonitor.Create(0);
  TRY
    { This is the load-bearing fact behind the whole design: AllocateHWnd makes a hidden top-level
      window, and the OS accepts a clipboard format listener on it. If this ever fails, the class
      must go back to borrowing the caller form handle. }
    Assert.IsTrue(FMonitor.Registered, 'AddClipboardFormatListener refused an AllocateHWnd window');
    Assert.IsTrue(FMonitor.Active,     'A freshly created monitor must be Active');
  FINALLY
    FreeAndNil(FMonitor);
  END;
end;


procedure TTestClipboard.TestMonitor_DebounceCollapsesBurst;
begin
  FMonitor:= TClipboardMonitor.Create(150);
  TRY
    FMonitor.OnChange:= MonitorChanged;
    PumpMessages(60);
    FFireCount:= 0;

    { Three writes with NO pump in between, so all three notifications queue up. This is what
      Thunderbird does for one copy: plain text, then HTML, each firing its own message. }
    SetClipboardText('burst one');
    SetClipboardText('burst two');
    SetClipboardText('burst three');
    PumpMessages(500);

    Assert.AreEqual(1, FFireCount, 'Three clipboard writes inside the debounce window must collapse into ONE OnChange');
  FINALLY
    FreeAndNil(FMonitor);
  END;
end;


procedure TTestClipboard.TestMonitor_InactiveDoesNotFire;
begin
  FMonitor:= TClipboardMonitor.Create(0);
  TRY
    FMonitor.OnChange:= MonitorChanged;
    FMonitor.Active:= FALSE;
    Assert.IsFalse(FMonitor.Registered, 'Active:= FALSE must unregister the clipboard listener');

    PumpMessages(60);
    FFireCount:= 0;

    SetClipboardText('this must not be collected');
    PumpMessages(300);
    Assert.AreEqual(0, FFireCount, 'A deactivated monitor must not raise OnChange');

    { and back on again }
    FMonitor.Active:= TRUE;
    Assert.IsTrue(FMonitor.Registered, 'Active:= TRUE must re-register the listener');
    PumpMessages(60);
    FFireCount:= 0;

    SetClipboardText('this one must be collected');
    PumpMessages(300);
    Assert.AreEqual(1, FFireCount, 'A reactivated monitor must raise OnChange again');
  FINALLY
    FreeAndNil(FMonitor);
  END;
end;


{ Pins down real, documented behaviour rather than wishful behaviour. WM_CLIPBOARDUPDATE is POSTED,
  not sent, so a handler that writes to the clipboard does NOT re-enter synchronously - it queues a
  fresh notification that arrives after the handler returned. The FInNotify guard cannot catch that
  one. So the write is echoed back exactly once, and a handler that keeps writing would keep going:
  any handler that writes to the clipboard must be idempotent. }
procedure TTestClipboard.TestMonitor_HandlerWriteEchoesOnce;
begin
  FMonitor:= TClipboardMonitor.Create(0);
  TRY
    FMonitor.OnChange:= MonitorChangedThatWrites;
    PumpMessages(60);
    FFireCount:= 0;

    SetClipboardText('trigger');
    PumpMessages(400);

    Assert.AreEqual(2, FFireCount, 'Expected the original change plus exactly one echo of the handler own write');
  FINALLY
    FreeAndNil(FMonitor);
  END;
end;


{ AllocateHWnd registers one window class for the whole process. Creating a monitor, freeing it and
  creating another must work - otherwise no program could ever restart monitoring. }
procedure TTestClipboard.TestMonitor_SecondInstanceWorks;
VAR FirstOne: TClipboardMonitor;
begin
  FirstOne:= TClipboardMonitor.Create(0);
  TRY
    Assert.IsTrue(FirstOne.Registered, 'First monitor did not register');
  FINALLY
    FreeAndNil(FirstOne);
  END;

  FMonitor:= TClipboardMonitor.Create(0);
  TRY
    FMonitor.OnChange:= MonitorChanged;
    Assert.IsTrue(FMonitor.Registered, 'Second monitor did not register after the first was freed');

    PumpMessages(60);
    FFireCount:= 0;

    SetClipboardText('after recreate');
    PumpMessages(300);
    Assert.AreEqual(1, FFireCount, 'The second monitor must still receive clipboard notifications');
  FINALLY
    FreeAndNil(FMonitor);
  END;
end;


procedure TTestClipboard.TestMonitor_FiresOnClipboardChange;
begin
  FMonitor:= TClipboardMonitor.Create(0);                  { 0 = no debounce, so this test is deterministic }
  TRY
    FMonitor.OnChange:= MonitorChanged;
    Assert.IsTrue(FMonitor.Registered, 'AddClipboardFormatListener refused our own window - nothing else in this class can work');

    PumpMessages(60);                                      { drain whatever Setup left in the queue }
    FFireCount:= 0;

    SetClipboardText('LightSaber TClipboardMonitor test');
    PumpMessages(300);

    Assert.AreEqual(1, FFireCount, 'OnChange must fire exactly once for one clipboard write');
  FINALLY
    FreeAndNil(FMonitor);
  END;
end;


{-------------------------------------------------------------------------------------------------------------
   A clipboard that cannot be opened
-------------------------------------------------------------------------------------------------------------}

procedure TBusyClipboard.Open;
begin
  Inc(OpenCount);
  LastOpen:= GetTickCount;
  raise EClipboardException.Create('Another program holds the clipboard');
end;


{ The waits are 30, 60, 120, 240 and 480 ms, together 930. The next one would be 960 ms and end at 1890.
  It must be cut to the time that is left, and one more read must follow it. }
procedure TTestBusyClipboard.TestStringFromClipboard_KeepsTheTimeLimit;
CONST
  Limit = 1000;
VAR
  Busy: TBusyClipboard;
  Saved: TClipboard;
  Text: string;
  Start, Elapsed: Cardinal;
begin
  { HasFormat asks Windows, so the routine reaches its loop only while some text is on the clipboard }
  if NOT Clipboard.HasFormat(CF_UNICODETEXT) then
    begin
      Assert.Pass('Skipped: no text on the clipboard now');
      EXIT;
    end;

  Busy := TBusyClipboard.Create;
  Saved:= SetClipboard(Busy);
  TRY
    Start:= GetTickCount;
    Text:= StringFromClipboard(Limit);
    Elapsed:= GetTickCount - Start;
  FINALLY
    SetClipboard(Saved);
  END;

  TRY
    Assert.AreEqual('', Text, 'No text could be read');
    Assert.IsTrue(Busy.OpenCount > 1, 'It must try again');
    Assert.IsTrue(Elapsed < Limit + 500, 'It took ' + IntToStr(Elapsed) + ' ms');
    Assert.IsTrue(Busy.LastOpen - Start >= Limit, 'The last read came after ' + IntToStr(Busy.LastOpen - Start) + ' ms');
  FINALLY
    FreeAndNil(Busy);
  END;
end;


initialization
  if clipboardTestsWanted then      { See the unit header }
    begin
      TDUnitX.RegisterTestFixture(TTestClipboard);
      TDUnitX.RegisterTestFixture(TTestBusyClipboard);
    end;

end.
