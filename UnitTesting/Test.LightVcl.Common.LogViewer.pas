unit Test.LightVcl.Common.LogViewer;

{=============================================================================================================
   Unit tests for LightVcl.Common.LogViewer
   Tests log viewer component functionality, filtering, and clipboard operations
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Vcl.Forms,
  Vcl.Graphics,
  LightCore.LogTypes,
  LightCore.LogRam;

type
  [TestFixture]
  TTestLogViewer = class
  private
    FTestForm: TForm;
    FRunFolder: string;
    procedure checkSavedRtf(CONST MultiLineMsg: string);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Constructor Tests }
    [Test]
    procedure TestCreate_InitializesRamLog;

    [Test]
    procedure TestCreate_DefaultProperties;

    { The text that CopyVisible sends to the clipboard. CopyVisible itself is never called: the clipboard belongs to the user }
    [Test]
    procedure TestFilteredText_AllLinesThatPassTheFilter;

    { AssignExternalRamLog Tests }
    [Test]
    procedure TestAssignExternalRamLog_NilParameter_ShouldRaise;

    [Test]
    procedure TestAssignExternalRamLog_ValidLog_Assigns;

    [Test]
    procedure TestAssignExternalRamLog_SecondViewerOnSameLog;

    { SaveAsRtf Tests }
    [Test]
    procedure TestSaveAsRtf_EmptyPath_ShouldRaise;

    [Test]
    procedure TestSaveAsRtf_LoneLF_SavedAsTwoLines;

    [Test]
    procedure TestSaveAsRtf_CRLF_SavedAsTwoLines;

    [Test]
    procedure TestSaveAsRtf_DarkStyle_ColorsForWhitePaper;

    { Verbosity2Color Tests }
    [Test]
    procedure TestVerbosity2Color_Debug;

    [Test]
    procedure TestVerbosity2Color_Verbose;

    [Test]
    procedure TestVerbosity2Color_Errors;

    [Test]
    procedure TestVerbosity2Color_AllLevels;

    { Count Tests }
    [Test]
    procedure TestCount_EmptyLog;

    [Test]
    procedure TestCount_WithEntries;

    { Verbosity Filter Tests }
    [Test]
    procedure TestVerbosityFilter_DefaultValue;

    { Follow Tests }
    [Test]
    procedure TestFollow_AtBottom_ShowsTheNewestLine;
    [Test]
    procedure TestFollow_ScrolledUp_StaysOnTheSameLines;
    [Test]
    procedure TestFollow_BackAtTheBottom_FollowsAgain;
    [Test]
    procedure TestFollow_RingDropWhileScrolledUp_KeepsTheSameTopLine;
    [Test]
    procedure TestFollow_AutoScrollOff_NeverFollows;

    { Refresh timer + time format Tests }
    [Test]
    procedure TestRefreshInterval_DefaultOff_RedrawsAtOnce;
    [Test]
    procedure TestRefreshInterval_On_RedrawsOnTheTimer;

    { HiDPI Tests }
    [Test]
    procedure TestHiDpi_ChildSizesScaleAt144;

    { T166: the column "Time" was measured with the font from before the change, so it cut the hour }
    [Test]
    [TestCase('150 percent', '144')]
    [TestCase('200 percent', '192')]
    procedure TestHiDpi_TimeColumnFollowsTheScale(PPI: Integer);
    [Test]
    procedure TestFontChange_TimeColumnFollowsTheFont;

    { The rows kept their height of 22 px, so the text of a bigger font was cut at the bottom }
    [Test]
    [TestCase('9 points',  '9')]
    [TestCase('10 points', '10')]
    [TestCase('12 points', '12')]
    [TestCase('16 points', '16')]
    procedure TestRowHeight_FitsTheFont(FontSize: Integer);
  end;

implementation

uses
  System.IOUtils, System.Types,
  Winapi.Windows, Winapi.Messages,
  Vcl.ComCtrls, Vcl.Controls, Vcl.StdCtrls, Vcl.Grids,
  LightVcl.Common.LogViewer,
  Test.RunFolder;

CONST
  RowHeight = 22;    { TLogViewer.CreateWnd sets DefaultRowHeight to 22 }
  PageRows  = 5;     { The test viewer shows 5 data rows under the header }
  RunPrefix = 'TestVclLogViewer';


{ A viewer with a window, 5 data rows high, on Form }
function NewViewer(Form: TForm): TLogViewer;
begin
  Result:= TLogViewer.Create(Form);
  Result.Parent:= Form;
  Result.Height:= RowHeight * (PageRows + 1);
  Result.HandleNeeded;
end;


{ The viewer's own scroll bar. Setting its Position is what a user's drag does: it fires OnChange. }
function ScrollBarOf(Viewer: TLogViewer): TScrollBar;
VAR i: Integer;
begin
  for i:= 0 to Viewer.ControlCount - 1 do
    if Viewer.Controls[i] is TScrollBar
    then EXIT(TScrollBar(Viewer.Controls[i]));
  Result:= NIL;
  Assert.Fail('The viewer has no scroll bar');
end;


{ The viewer's own grid }
function GridOf(Viewer: TLogViewer): TStringGrid;
VAR i: Integer;
begin
  for i:= 0 to Viewer.ControlCount - 1 do
    if Viewer.Controls[i] is TStringGrid
    then EXIT(TStringGrid(Viewer.Controls[i]));
  Result:= NIL;
  Assert.Fail('The viewer has no grid');
end;


procedure AddLines(Viewer: TLogViewer; First, Last: Integer);
VAR i: Integer;
begin
  for i:= First to Last do
    Viewer.RamLog.AddInfo('L' + IntToStr(i));
end;


{ The first visible message }
function TopLine(Viewer: TLogViewer): string;
VAR Text: string;
begin
  Text:= Viewer.VisibleText;
  if Pos(sLineBreak, Text) > 0
  then Result:= Copy(Text, 1, Pos(sLineBreak, Text) - 1)
  else Result:= Text;
end;

{ FRunFolder is <temp>\TestVclLogViewer_<GUID>\ (Test.RunFolder): the SaveAsRtf tests write there; TearDown deletes it }
procedure TTestLogViewer.Setup;
begin
  FRunFolder:= NewRunFolder(RunPrefix);
  FTestForm:= TForm.Create(NIL);
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;
end;

procedure TTestLogViewer.TearDown;
begin
  FreeAndNil(FTestForm);
  DeleteRunFolder(FRunFolder, RunPrefix);
  FRunFolder:= '';
end;

{ Constructor Tests }

procedure TTestLogViewer.TestCreate_InitializesRamLog;
var
  LogViewer: TLogViewer;
begin
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    LogViewer.Parent:= FTestForm;
    Assert.IsNotNull(LogViewer.RamLog, 'RamLog should be initialized');
  finally
    FreeAndNil(LogViewer);
  end;
end;

procedure TTestLogViewer.TestCreate_DefaultProperties;
var
  LogViewer: TLogViewer;
begin
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    LogViewer.Parent:= FTestForm;
    Assert.IsFalse(LogViewer.ShowTime, 'ShowTime should default to False');
    Assert.IsFalse(LogViewer.ShowDate, 'ShowDate should default to False');
    Assert.IsTrue(LogViewer.AutoScroll, 'AutoScroll should default to True');
    Assert.AreEqual(lvVerbose, LogViewer.Verbosity, 'Verbosity should default to lvVerbose');
    Assert.AreEqual('hh:nn', LogViewer.TimeFormat, 'TimeFormat should default to hh:nn, as before the option existed');
    Assert.AreEqual(0, LogViewer.RefreshInterval, 'The redraw timer should be off by default');
  finally
    FreeAndNil(LogViewer);
  end;
end;

{ AssignExternalRamLog Tests }

procedure TTestLogViewer.TestAssignExternalRamLog_NilParameter_ShouldRaise;
var
  LogViewer: TLogViewer;
begin
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    LogViewer.Parent:= FTestForm;
    Assert.WillRaise(
      procedure
      begin
        LogViewer.AssignExternalRamLog(NIL);
      end,
      Exception);
  finally
    FreeAndNil(LogViewer);
  end;
end;

procedure TTestLogViewer.TestAssignExternalRamLog_ValidLog_Assigns;
var
  LogViewer: TLogViewer;
  ExternalLog: TRamLog;
begin
  LogViewer:= TLogViewer.Create(FTestForm);
  ExternalLog:= TRamLog.Create(FALSE, NIL);
  try
    LogViewer.Parent:= FTestForm;
    ExternalLog.AddInfo('Test message');

    LogViewer.AssignExternalRamLog(ExternalLog);

    Assert.AreSame(ExternalLog, LogViewer.RamLog, 'RamLog should be assigned to external log');
  finally
    FreeAndNil(LogViewer);
    FreeAndNil(ExternalLog);
  end;
end;


{ The case of TAppData.CreateMainForm: the hidden log window already shows AppData.RamLog, then a viewer on the main form attaches to the same log.
  Then the first viewer is freed: its destructor must detach only itself. If it stayed attached, the AddInfo below would call Populate on the freed viewer. }
procedure TTestLogViewer.TestAssignExternalRamLog_SecondViewerOnSameLog;
var
  First, Second: TLogViewer;
  ExternalLog: TRamLog;
begin
  ExternalLog:= TRamLog.Create(FALSE, NIL);   { ShowOnError FALSE: no window may pop up during a test run }
  First := TLogViewer.Create(FTestForm);
  Second:= TLogViewer.Create(FTestForm);
  try
    First.Parent := FTestForm;
    Second.Parent:= FTestForm;

    First.AssignExternalRamLog(ExternalLog);
    Second.AssignExternalRamLog(ExternalLog);
    Assert.AreSame(ExternalLog, First.RamLog,  'The first viewer must still show the shared log');
    Assert.AreSame(ExternalLog, Second.RamLog, 'The second viewer must show the shared log');

    FreeAndNil(First);
    ExternalLog.AddInfo('After the first viewer is gone');
    Assert.AreEqual(1, Second.Count, 'The second viewer must still read the shared log');
  finally
    FreeAndNil(Second);
    FreeAndNil(First);
    FreeAndNil(ExternalLog);
  end;
end;

{ SaveAsRtf Tests }

procedure TTestLogViewer.TestSaveAsRtf_EmptyPath_ShouldRaise;
var
  LogViewer: TLogViewer;
begin
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    LogViewer.Parent:= FTestForm;
    Assert.WillRaise(
      procedure
      begin
        LogViewer.SaveAsRtf('');
      end,
      Exception);
  finally
    FreeAndNil(LogViewer);
  end;
end;


{ Saves a log of three entries, the middle one MultiLineMsg ('Line A' + a break + 'Line B'), then reads the RTF file back into a rich edit.
  The file must hold four paragraphs in order: the break inside the entry is kept, and no line is lost or doubled. }
procedure TTestLogViewer.checkSavedRtf(CONST MultiLineMsg: string);
var
  LogViewer: TLogViewer;
  Reader: TRichEdit;
  TempFile: string;
begin
  TempFile:= FRunFolder + 'Test_LogViewer_SaveAsRtf.rtf';
  LogViewer:= TLogViewer.Create(FTestForm);
  Reader:= TRichEdit.Create(NIL);
  try
    LogViewer.Parent:= FTestForm;
    LogViewer.RamLog.AddInfo('First');
    LogViewer.RamLog.AddInfo(MultiLineMsg);
    LogViewer.RamLog.AddImpo('Last');   { Not AddError: the log of a TLogViewer has ShowOnError TRUE, and an error would show the test form }
    Assert.AreEqual(3, LogViewer.RamLog.Count(FALSE, lvDebug), 'Precondition: the multi-line message is one entry');

    LogViewer.SaveAsRtf(TempFile);
    Assert.IsTrue(FileExists(TempFile), 'SaveAsRtf must write the file');
    Assert.IsTrue(TFile.ReadAllText(TempFile).StartsWith('{\rtf'), 'The file must be RTF');

    Reader.Visible:= FALSE;
    Reader.Parent:= FTestForm;
    Reader.PlainText:= FALSE;
    Reader.Lines.LoadFromFile(TempFile);

    Assert.AreEqual(4, Reader.Lines.Count, 'Three entries, one of them on two lines, are four lines');
    Assert.AreEqual('First',  Reader.Lines[0]);
    Assert.AreEqual('Line A', Reader.Lines[1]);
    Assert.AreEqual('Line B', Reader.Lines[2]);
    Assert.AreEqual('Last',   Reader.Lines[3]);
  finally
    FreeAndNil(Reader);
    FreeAndNil(LogViewer);
  end;
end;


procedure TTestLogViewer.TestSaveAsRtf_LoneLF_SavedAsTwoLines;
begin
  checkSavedRtf('Line A'#10'Line B');
end;


procedure TTestLogViewer.TestSaveAsRtf_CRLF_SavedAsTwoLines;
begin
  checkSavedRtf('Line A'#13#10'Line B');
end;


TYPE
  { A viewer in a program with a dark style. No style is loaded in this test program }
  TDarkLogViewer = class(TLogViewer)
  public
    function IsLightStyleColor(AColor: TColor): Boolean; override;
  end;

function TDarkLogViewer.IsLightStyleColor(AColor: TColor): Boolean;
begin
  Result:= FALSE;
end;


procedure TTestLogViewer.TestSaveAsRtf_DarkStyle_ColorsForWhitePaper;
CONST
  White  = '\red255\green255\blue255';     { lvInfos   on a dark screen }
  Silver = '\red192\green192\blue192';     { lvVerbose on a dark screen }
VAR
  LogViewer: TDarkLogViewer;
  TempFile, Content: string;
begin
  TempFile:= FRunFolder + 'Test_LogViewer_DarkStyle.rtf';
  LogViewer:= TDarkLogViewer.Create(FTestForm);
  TRY
    LogViewer.Parent:= FTestForm;
    LogViewer.RamLog.AddInfo('Info line');
    LogViewer.RamLog.AddVerb('Verbose line');
    LogViewer.SaveAsRtf(TempFile);
  FINALLY
    FreeAndNil(LogViewer);
  END;

  Content:= TFile.ReadAllText(TempFile);
  Assert.IsTrue(Pos('Info line', Content) > 0, 'The file holds the log');
  Assert.IsTrue(Pos('\colortbl', Content) > 0, 'The file holds colors');
  Assert.AreEqual(0, Pos(White,  Content), 'White text cannot be read on white paper');
  Assert.AreEqual(0, Pos(Silver, Content), 'Light gray text cannot be read on white paper');
end;

{ Verbosity2Color Tests }

procedure TTestLogViewer.TestVerbosity2Color_Debug;
begin
  Assert.AreEqual(TColor($909090), Verbosity2Color(lvDebug), 'Debug should be light gray');
end;

procedure TTestLogViewer.TestVerbosity2Color_Verbose;
begin
  Assert.AreEqual(TColor($808080), Verbosity2Color(lvVerbose), 'Verbose should be silver');
end;

procedure TTestLogViewer.TestVerbosity2Color_Errors;
begin
  Assert.AreEqual(clRed, Verbosity2Color(lvErrors), 'Errors should be red');
end;

procedure TTestLogViewer.TestVerbosity2Color_AllLevels;
VAR
  i, j: Integer;
begin
  { A color of 0 is clBlack, which lvInfos legitimately uses in light mode, so "not zero" proves
    nothing. What the mapping must guarantee is that every level gets its OWN color.
    The loops run over Integer, not over TLogVerbLvl: Succ() on the last enumeration member is a
    range check error in a build that has range checking on. }
  for i:= Ord(Low(TLogVerbLvl)) to Ord(High(TLogVerbLvl)) do
    for j:= i+1 to Ord(High(TLogVerbLvl)) do
      begin
        Assert.AreNotEqual(Integer(Verbosity2Color(TLogVerbLvl(i), FALSE)), Integer(Verbosity2Color(TLogVerbLvl(j), FALSE)), 'Light mode: two levels share one color');
        Assert.AreNotEqual(Integer(Verbosity2Color(TLogVerbLvl(i), TRUE )), Integer(Verbosity2Color(TLogVerbLvl(j), TRUE )), 'Dark mode: two levels share one color');
      end;

  { Anchor the three levels a user actually recognises by color }
  Assert.AreEqual(Integer(clBlack), Integer(Verbosity2Color(lvInfos , FALSE)), 'lvInfos should be black in light mode');
  Assert.AreEqual(Integer(clWhite), Integer(Verbosity2Color(lvInfos , TRUE )), 'lvInfos should be white in dark mode');
  Assert.AreEqual(Integer(clRed)  , Integer(Verbosity2Color(lvErrors, FALSE)), 'lvErrors should be red');
end;

{ Count Tests }

procedure TTestLogViewer.TestCount_EmptyLog;
var
  LogViewer: TLogViewer;
begin
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    LogViewer.Parent:= FTestForm;
    Assert.AreEqual(0, LogViewer.Count, 'Count should be 0 for empty log');
  finally
    FreeAndNil(LogViewer);
  end;
end;

procedure TTestLogViewer.TestCount_WithEntries;
var
  LogViewer: TLogViewer;
begin
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    LogViewer.Parent:= FTestForm;
    LogViewer.RamLog.ShowOnError:= FALSE;   { It is TRUE in the log of a TLogViewer, and AddError below would then show the test form }

    LogViewer.RamLog.AddDebug('Debug 1');
    LogViewer.RamLog.AddInfo('Message 1');
    LogViewer.RamLog.AddInfo('Message 2');
    LogViewer.RamLog.AddError('Error 1');

    { Count is the number of lines at or above Verbosity (lvVerbose by default), so the debug line is not counted }
    Assert.AreEqual(3, LogViewer.Count, 'Two infos and one error are at or above lvVerbose; the debug line is not');

    LogViewer.Verbosity:= lvErrors;
    Assert.AreEqual(1, LogViewer.Count, 'Only the error line is at or above lvErrors');
  finally
    FreeAndNil(LogViewer);
  end;
end;

{ Verbosity Filter Tests }

procedure TTestLogViewer.TestVerbosityFilter_DefaultValue;
var
  LogViewer: TLogViewer;
begin
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    LogViewer.Parent:= FTestForm;
    Assert.AreEqual(lvVerbose, LogViewer.Verbosity, 'Default verbosity should be lvVerbose');
  finally
    FreeAndNil(LogViewer);
  end;
end;


{ Follow Tests }

procedure TTestLogViewer.TestFollow_AtBottom_ShowsTheNewestLine;
var Viewer: TLogViewer;
begin
  Viewer:= NewViewer(FTestForm);
  try
    AddLines(Viewer, 1, 50);
    Assert.IsTrue(Viewer.Following, 'A new viewer follows the newest line');
    Assert.AreEqual(50, Viewer.LineCount);
    Assert.AreEqual(50 - PageRows, Viewer.TopRow);
    Assert.AreEqual('L46' + sLineBreak + 'L47' + sLineBreak + 'L48' + sLineBreak + 'L49' + sLineBreak + 'L50', Viewer.VisibleText);
  finally
    FreeAndNil(Viewer);
  end;
end;


procedure TTestLogViewer.TestFollow_ScrolledUp_StaysOnTheSameLines;
var Viewer: TLogViewer;
begin
  Viewer:= NewViewer(FTestForm);
  try
    AddLines(Viewer, 1, 50);
    ScrollBarOf(Viewer).Position:= 10;     { The user scrolls up }
    Assert.IsFalse(Viewer.Following, 'A user who scrolled up must not be followed');
    Assert.AreEqual('L11', TopLine(Viewer));

    AddLines(Viewer, 51, 80);
    Assert.AreEqual(10, Viewer.TopRow, 'New lines must not move the view of a user who scrolled up');
    Assert.AreEqual('L11', TopLine(Viewer));
    Assert.AreEqual(80, Viewer.LineCount);
  finally
    FreeAndNil(Viewer);
  end;
end;


procedure TTestLogViewer.TestFollow_BackAtTheBottom_FollowsAgain;
var
  Viewer: TLogViewer;
  Bar: TScrollBar;
begin
  Viewer:= NewViewer(FTestForm);
  try
    AddLines(Viewer, 1, 50);
    Bar:= ScrollBarOf(Viewer);
    Bar.Position:= 10;
    Bar.Position:= Bar.Max;                { The user scrolls back to the bottom }
    Assert.IsTrue(Viewer.Following, 'At the bottom the view must follow again');

    AddLines(Viewer, 51, 51);
    Assert.AreEqual('L47', TopLine(Viewer), 'The newest line must be in view');
    Assert.IsTrue(Viewer.VisibleText.EndsWith('L51'));
  finally
    FreeAndNil(Viewer);
  end;
end;


{ The ring drops old lines above the user's view: the view must move back by the dropped lines, so the same line stays on top }
procedure TTestLogViewer.TestFollow_RingDropWhileScrolledUp_KeepsTheSameTopLine;
var Viewer: TLogViewer;
begin
  Viewer:= NewViewer(FTestForm);
  try
    Viewer.RamLog.RingSize:= 100;
    AddLines(Viewer, 1, 100);
    ScrollBarOf(Viewer).Position:= 20;
    Assert.AreEqual('L21', TopLine(Viewer));

    AddLines(Viewer, 101, 101);            { 101 > 100: the ring drops 1 + 10 lines }
    Assert.AreEqual(90, Viewer.LineCount, 'Precondition: the ring dropped 11 lines');
    Assert.AreEqual(9, Viewer.TopRow, 'TopRow must move back by the 11 dropped lines');
    Assert.AreEqual('L21', TopLine(Viewer), 'The same line must stay at the top of the view');
    Assert.IsFalse(Viewer.Following);
  finally
    FreeAndNil(Viewer);
  end;
end;


procedure TTestLogViewer.TestFollow_AutoScrollOff_NeverFollows;
var Viewer: TLogViewer;
begin
  Viewer:= NewViewer(FTestForm);
  try
    Viewer.AutoScroll:= FALSE;
    AddLines(Viewer, 1, 50);
    Assert.IsFalse(Viewer.Following);
    Assert.AreEqual(0, Viewer.TopRow, 'With AutoScroll off the view stays at the top');
    Assert.AreEqual('L1', TopLine(Viewer));
  finally
    FreeAndNil(Viewer);
  end;
end;


{ Refresh timer + time format Tests }

procedure TTestLogViewer.TestRefreshInterval_DefaultOff_RedrawsAtOnce;
var Viewer: TLogViewer;
begin
  Viewer:= NewViewer(FTestForm);
  try
    Assert.AreEqual(0, Viewer.RefreshInterval);
    AddLines(Viewer, 1, 1);
    Assert.AreEqual('L1', Viewer.VisibleText, 'Without the timer a new line must be in view at once');
  finally
    FreeAndNil(Viewer);
  end;
end;


procedure TTestLogViewer.TestRefreshInterval_On_RedrawsOnTheTimer;
var
  Viewer: TLogViewer;
  Start: UInt64;
begin
  Viewer:= NewViewer(FTestForm);
  try
    AddLines(Viewer, 1, 1);
    Viewer.RefreshInterval:= 50;
    AddLines(Viewer, 2, 2);
    Assert.AreEqual('L1', Viewer.VisibleText, 'With the timer on, a new line must wait for the timer');

    Start:= GetTickCount64;
    while (Viewer.LineCount < 2) AND (GetTickCount64 - Start < 3000) do
      begin
        Application.ProcessMessages;
        Sleep(5);
      end;
    Assert.AreEqual('L1' + sLineBreak + 'L2', Viewer.VisibleText, 'The timer must redraw the view');

    AddLines(Viewer, 3, 3);
    Viewer.RefreshInterval:= 0;            { Switching the timer off redraws what is waiting }
    Assert.IsTrue(Viewer.VisibleText.EndsWith('L3'));
  finally
    FreeAndNil(Viewer);
  end;
end;



{ HiDPI Tests }

{ A form that opens at 150 % (144 PPI). VCL scales the form and every child it holds before any window exists
  (a DFM form: TCustomForm.Loaded calls ScaleForCurrentDPI; here: ScaleForPPI on a form without a window, then TControl.SetParent scales the viewer and its children to the form's PPI).
  TLogViewer.CreateWnd runs after that, so a size written there would stay at its 96 PPI value. }
procedure TTestLogViewer.TestHiDpi_ChildSizesScaleAt144;
CONST
  PPI = 144;
VAR
  Form: TForm;
  Viewer: TLogViewer;
  Grid: TStringGrid;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Form.ScaleForPPI(PPI);
    Assert.AreEqual(PPI, Form.PixelsPerInch, 'Precondition: the form is at 144 PPI');

    Viewer:= TLogViewer.Create(Form);
    Viewer.Parent:= Form;
    Grid:= GridOf(Viewer);

    { Control: the scaling reached the children before the window. TCustomGrid.Create sets DefaultColWidth to 64 (Vcl.Grids.pas:1579), and TLogViewer never sets it }
    Assert.AreEqual(PPI, Viewer.CurrentPPI, 'Precondition: the viewer was scaled to 144 PPI');
    Assert.AreEqual(MulDiv(64, PPI, 96), Grid.DefaultColWidth, 'Precondition: the grid was scaled before the window exists');

    Viewer.HandleNeeded;   { Runs TLogViewer.CreateWnd }
    Assert.AreEqual(PPI, Form.PixelsPerInch, 'Precondition: creating the window did not scale the form back');

    { One string, so a failure shows both numbers }
    Assert.AreEqual(
      'ScrollBar.Width='     + IntToStr(MulDiv(12, PPI, 96)) + ' DefaultRowHeight=' + IntToStr(MulDiv(22, PPI, 96)),
      'ScrollBar.Width='     + IntToStr(ScrollBarOf(Viewer).Width) + ' DefaultRowHeight=' + IntToStr(Grid.DefaultRowHeight),
      'Child sizes at 144 PPI (T139)');
  finally
    FreeAndNil(Form);
  end;
end;



{ The pixels that a date and time need in the first column. Measured on a canvas of our own.
  GridDrawCell starts the text 5 px right of the cell edge. }
function TimeTextWidth(Grid: TStringGrid): Integer;
VAR BMP: Vcl.Graphics.TBitmap;
begin
  BMP:= Vcl.Graphics.TBitmap.Create;
  try
    BMP.Canvas.Font:= Grid.Font;
    Result:= BMP.Canvas.TextWidth(DateToStr(Now) + ' 00:00') + 5;
  finally
    FreeAndNil(BMP);
  end;
end;


{ A viewer that fills the form and shows date and time }
function NewTimeViewer(Form: TForm): TLogViewer;
begin
  Result:= NewViewer(Form);
  Result.Align:= alClient;
  Result.ShowDate:= TRUE;
  Result.ShowTime:= TRUE;
end;


{ Tells the form what Windows tells it when it moves to a monitor with another scale: the new PPI and a new rectangle.
  Not ScaleForPPI: without a rectangle the viewer keeps its scaled size, so it gets no Resize between the new size and the new font, and the fault stays hidden. }
procedure MoveToMonitor(Form: TForm; PPI: Integer);
VAR R: TRect;
begin
  R:= Form.BoundsRect;
  R.Width := MulDiv(R.Width,  PPI, Form.PixelsPerInch);
  R.Height:= MulDiv(R.Height, PPI, Form.PixelsPerInch);
  Form.HandleNeeded;
  Form.Perform(WM_DPICHANGED, MakeWParam(PPI, PPI), LPARAM(@R));
  Assert.AreEqual(PPI, Form.PixelsPerInch, 'Precondition: the form follows the monitor');
end;


{ The form moves to a monitor with another scale and back. Never shown. }
procedure TTestLogViewer.TestHiDpi_TimeColumnFollowsTheScale(PPI: Integer);
VAR
  Grid: TStringGrid;
  WidthAt96: Integer;
begin
  Grid:= GridOf(NewTimeViewer(FTestForm));
  WidthAt96:= Grid.ColWidths[0];
  Assert.IsTrue(WidthAt96 >= TimeTextWidth(Grid), 'Precondition: at 96 PPI the time fits');

  MoveToMonitor(FTestForm, PPI);
  Assert.AreEqual(PPI, Grid.Font.PixelsPerInch, 'Precondition: the font of the grid was scaled');
  Assert.IsTrue(Grid.ColWidths[0] >= TimeTextWidth(Grid),
    'The column is ' + IntToStr(Grid.ColWidths[0]) + ' px, the time needs ' + IntToStr(TimeTextWidth(Grid)) + ' px');
  Assert.AreEqual(Grid.ClientWidth, Grid.ColWidths[0] + Grid.ColWidths[1] + Grid.GridLineWidth, 'The two columns must fill the grid');

  MoveToMonitor(FTestForm, 96);
  Assert.AreEqual(WidthAt96, Grid.ColWidths[0], 'Back at 96 PPI the column must have its first width again');
end;


{ The same fault without a change of scale: the user chooses a bigger font }
procedure TTestLogViewer.TestFontChange_TimeColumnFollowsTheFont;
VAR Grid: TStringGrid;
begin
  Grid:= GridOf(NewTimeViewer(FTestForm));
  FTestForm.Font.Size:= FTestForm.Font.Size + 8;
  Assert.AreEqual(FTestForm.Font.Size, Grid.Font.Size, 'Precondition: the grid takes the font of the form');
  Assert.IsTrue(Grid.ColWidths[0] >= TimeTextWidth(Grid),
    'The column is ' + IntToStr(Grid.ColWidths[0]) + ' px, the time needs ' + IntToStr(TimeTextWidth(Grid)) + ' px');
end;


{ GridDrawCell starts the text 2 px below the top of the cell, so the row needs the text height plus 2.
  Checked at 96 PPI, on a monitor at 200 %, and back. Then a small font again: the rows get their first height back. }
procedure TTestLogViewer.TestRowHeight_FitsTheFont(FontSize: Integer);
VAR
  Grid: TStringGrid;
  Viewer: TLogViewer;
  HeightAt96: Integer;

  procedure check(const When: string);
  VAR BMP: Vcl.Graphics.TBitmap;
  begin
    BMP:= Vcl.Graphics.TBitmap.Create;
    try
      BMP.Canvas.Font:= Grid.Font;
      Assert.IsTrue(Grid.DefaultRowHeight >= BMP.Canvas.TextHeight('gp') + 2,
        When + ': the row is ' + IntToStr(Grid.DefaultRowHeight) + ' px high, the text needs ' + IntToStr(BMP.Canvas.TextHeight('gp') + 2) + ' px');
    finally
      FreeAndNil(BMP);
    end;
    Assert.AreEqual(Grid.DefaultRowHeight, Grid.RowHeights[1], When + ': every row has the default height');
    Assert.AreEqual(Viewer.ClientHeight div Grid.DefaultRowHeight, Grid.RowCount, When + ': the rows fill the viewer');
  end;

begin
  FTestForm.Font.Name:= 'Segoe UI';
  FTestForm.Font.Size:= 9;
  Viewer:= NewTimeViewer(FTestForm);
  Grid:= GridOf(Viewer);
  Assert.AreEqual(RowHeight, Grid.DefaultRowHeight, 'Precondition: with 9 points the row keeps its normal height');

  FTestForm.Font.Size:= FontSize;
  check('at 96 PPI');
  HeightAt96:= Grid.DefaultRowHeight;
  MoveToMonitor(FTestForm, 192);
  check('at 192 PPI');
  MoveToMonitor(FTestForm, 96);
  check('back at 96 PPI');
  Assert.AreEqual(HeightAt96, Grid.DefaultRowHeight, 'Back at 96 PPI the row must have its first height again');

  FTestForm.Font.Size:= 9;
  Assert.AreEqual(RowHeight, Grid.DefaultRowHeight, 'With the small font the row is as high as before');
end;


type
  TLogViewerAccess = class(TLogViewer);   { Makes the protected FilteredText readable }


procedure TTestLogViewer.TestFilteredText_AllLinesThatPassTheFilter;
VAR
  Viewer: TLogViewer;
  Expected: string;
  i: Integer;
begin
  Viewer:= NewViewer(FTestForm);
  Assert.AreEqual('', TLogViewerAccess(Viewer).FilteredText, 'Empty log');

  Expected:= '';
  for i:= 1 to 3*PageRows do             { More than one page: lines out of view count too }
    begin
      Viewer.RamLog.AddInfo('Info ' + IntToStr(i));
      Viewer.RamLog.AddWarn('Warning ' + IntToStr(i), FALSE, laNever);
      Expected:= Expected + 'Warning ' + IntToStr(i) + #13#10;
    end;
  Viewer.RamLog.AddError('Last error', FALSE, laNever);
  Expected:= Expected + 'Last error' + #13#10;

  Viewer.Verbosity:= lvWarnings;
  Assert.AreEqual(Expected, TLogViewerAccess(Viewer).FilteredText);

  Viewer.Verbosity:= lvVerbose;
  Assert.StartsWith('Info 1'#13#10'Warning 1'#13#10, TLogViewerAccess(Viewer).FilteredText, 'Without a filter the info lines are there too');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLogViewer);

end.
