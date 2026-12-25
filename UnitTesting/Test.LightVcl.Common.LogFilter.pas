unit Test.LightVcl.Common.LogFilter;

{=============================================================================================================
   2026.12.03
   Unit tests for LightVcl.Common.LogFilter.pas
   The forms here get a window handle but are never shown.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.Forms,
  LightCore.LogTypes,
  LightVcl.Common.LogFilter;

type
  [TestFixture]
  TTestVclLogVerbFilter = class
  private
    FForm: TForm;
    function FindVerboLabel(Filter: TLogVerbFilter): TLabel;
    procedure LoadFromDfm(Root: TComponent; const DfmText: string);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestTrackBarChange_NoLog_UpdatesLabel;

    [Test]
    procedure TestTrackBarChange_NoLog_NoHandle_UpdatesLabel;

    { The label after the DFM was read }
    [Test]
    procedure TestLoadDfm_LabelShowsTheLoadedLevel;

    [Test]
    [TestCase('Filter first', 'False')]
    [TestCase('Viewer first', 'True')]
    procedure TestLoadDfm_WithLog_LabelShowsTheLevelOfTheLog(ViewerFirst: Boolean);

    { The filter and the log viewer point to each other: one of them is freed, the other one must still work }
    [Test]
    [TestCase('Same owner',   'False')]
    [TestCase('Other owners', 'True')]
    procedure TestFreeViewer_FilterForgetsIt(OtherOwner: Boolean);

    [Test]
    [TestCase('Same owner',   'False')]
    [TestCase('Other owners', 'True')]
    procedure TestFreeFilter_ViewerForgetsIt(OtherOwner: Boolean);

    { The two controls sit on two forms, and one form is freed with everything on it }
    [Test]
    procedure TestFreeFormOfViewer_FilterForgetsIt;
  end;

implementation

uses
  LightVcl.Common.LogViewer;


procedure TTestVclLogVerbFilter.Setup;
begin
  FForm:= TForm.CreateNew(NIL);   { Never shown }
end;


procedure TTestVclLogVerbFilter.TearDown;
begin
  FreeAndNil(FForm);
end;


{ The verbosity label is private; it is the only TLabel child of the filter. }
function TTestVclLogVerbFilter.FindVerboLabel(Filter: TLogVerbFilter): TLabel;
VAR i: Integer;
begin
  Result:= NIL;
  for i:= 0 to Filter.ControlCount-1 do
    if Filter.Controls[i] is TLabel
    then EXIT(TLabel(Filter.Controls[i]));
  Assert.IsNotNull(Result, 'The filter has a label');
end;


{ The constructor wires OnChange and writes the first caption ("Verbosity: Info"); creating the window must keep both.
  Moving the trackbar with no Log attached must still show the new level in the label. }
procedure TTestVclLogVerbFilter.TestTrackBarChange_NoLog_UpdatesLabel;
VAR Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FForm);   { Freed by FForm }
  Filter.Parent:= FForm;
  Filter.HandleNeeded;
  Assert.IsNull(Filter.Log, 'No Log attached');
  Assert.AreEqual('Verbosity: Info', FindVerboLabel(Filter).Caption, 'Caption written by the constructor');

  Filter.Verbosity:= lvErrors;             { Fires OnChange = TrackBarChange }
  Filter.TrackBarChange(NIL);

  Assert.AreEqual('Verbosity: Errors', FindVerboLabel(Filter).Caption);
end;


{ Without a window handle, a direct call must still update the label. }
procedure TTestVclLogVerbFilter.TestTrackBarChange_NoLog_NoHandle_UpdatesLabel;
VAR Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FForm);   { Freed by FForm }
  Filter.Verbosity:= lvWarnings;
  Filter.TrackBarChange(NIL);

  Assert.AreEqual('Verbosity: Warnings', FindVerboLabel(Filter).Caption);
end;


{ Reads the components of DfmText into Root, the way a form reads its DFM }
procedure TTestVclLogVerbFilter.LoadFromDfm(Root: TComponent; const DfmText: string);
VAR
  Text: TStringStream;
  Binary: TMemoryStream;
begin
  System.Classes.RegisterClass(TLogVerbFilter);
  System.Classes.RegisterClass(TLogViewer);

  Binary:= NIL;
  Text:= TStringStream.Create(DfmText);
  TRY
    Binary:= TMemoryStream.Create;
    ObjectTextToBinary(Text, Binary);
    Binary.Position:= 0;
    Binary.ReadComponent(Root);
  FINALLY
    FreeAndNil(Binary);
    FreeAndNil(Text);
  END;
end;


{ TrackBarChange exits while the DFM is read. The label must not stay at the level written by the constructor (Info) }
procedure TTestVclLogVerbFilter.TestLoadDfm_LabelShowsTheLoadedLevel;
VAR
  Root: TPanel;
  Filter: TLogVerbFilter;
begin
  Root:= TPanel.Create(NIL);
  TRY
    LoadFromDfm(Root,
      'object LogFilterRoot: TPanel'      + sLineBreak +
      '  object Filter: TLogVerbFilter'   + sLineBreak +
      '    TrackBar.Position = 1'         + sLineBreak +
      '    Verbosity = lvVerbose'         + sLineBreak +
      '  end'                             + sLineBreak +
      'end');

    Filter:= Root.FindComponent('Filter') as TLogVerbFilter;
    Assert.IsNotNull(Filter, 'The filter was read');
    Assert.IsTrue(Filter.Verbosity = lvVerbose, 'The level was read');
    Assert.AreEqual('Verbosity: Verbose', FindVerboLabel(Filter).Caption);
  FINALLY
    FreeAndNil(Root);
  END;
end;


procedure TTestVclLogVerbFilter.TestLoadDfm_WithLog_LabelShowsTheLevelOfTheLog(ViewerFirst: Boolean);
CONST
  FilterText = '  object Filter: TLogVerbFilter'   + sLineBreak +
               '    TrackBar.Position = 3'         + sLineBreak +
               '    Log = Viewer'                  + sLineBreak +
               '  end'                             + sLineBreak;
  ViewerText = '  object Viewer: TLogViewer'       + sLineBreak +
               '    Verbosity = lvErrors'          + sLineBreak +
               '  end'                             + sLineBreak;
VAR
  Root: TPanel;
  Filter: TLogVerbFilter;
  Controls: string;
begin
  if ViewerFirst
  then Controls:= ViewerText + FilterText
  else Controls:= FilterText + ViewerText;

  Root:= TPanel.Create(NIL);
  TRY
    LoadFromDfm(Root, 'object LogFilterRoot: TPanel' + sLineBreak + Controls + 'end');

    Filter:= Root.FindComponent('Filter') as TLogVerbFilter;
    Assert.IsNotNull(Filter, 'The filter was read');
    Assert.IsNotNull(Filter.Log, 'The filter is connected to the viewer');
    Assert.IsTrue(Filter.Verbosity = lvErrors, 'The filter took over the level of the viewer');
    Assert.AreEqual('Verbosity: Errors', FindVerboLabel(Filter).Caption);
  FINALLY
    FreeAndNil(Root);
  END;
end;


procedure TTestVclLogVerbFilter.TestFreeViewer_FilterForgetsIt(OtherOwner: Boolean);
VAR
  Filter: TLogVerbFilter;
  Viewer: TLogViewer;
begin
  Filter:= TLogVerbFilter.Create(FForm);   { Freed by FForm }
  if OtherOwner
  then Viewer:= TLogViewer.Create(NIL)
  else Viewer:= TLogViewer.Create(FForm);
  TRY
    Filter.Log:= Viewer;
    Assert.IsTrue(Filter.Log = Viewer, 'Connected');
  FINALLY
    FreeAndNil(Viewer);
  END;

  Assert.IsTrue(Filter.Log = NIL, 'The filter must forget the freed viewer');

  Filter.Verbosity:= lvErrors;             { The user moves the trackbar }
  Filter.TrackBarChange(NIL);
  Assert.AreEqual('Verbosity: Errors', FindVerboLabel(Filter).Caption, 'The filter still works');
end;


{ The viewer keeps the filter in a private field. If it still held the freed filter, the last write would use freed memory,
  which FastMM4 (FullDebugMode, Debug config) has overwritten, so the test ends with an error (Invalid class typecast) }
procedure TTestVclLogVerbFilter.TestFreeFilter_ViewerForgetsIt(OtherOwner: Boolean);
VAR
  Filter: TLogVerbFilter;
  Viewer: TLogViewer;
begin
  Viewer:= TLogViewer.Create(FForm);       { Freed by FForm }
  if OtherOwner
  then Filter:= TLogVerbFilter.Create(NIL)
  else Filter:= TLogVerbFilter.Create(FForm);
  TRY
    Filter.Log:= Viewer;
    Viewer.Verbosity:= lvWarnings;
    Assert.IsTrue(Filter.Verbosity = lvWarnings, 'Connected: the filter follows the viewer');
  FINALLY
    FreeAndNil(Filter);
  END;

  Viewer.Verbosity:= lvErrors;
  Assert.IsTrue(Viewer.Verbosity = lvErrors, 'The viewer still works');
end;


procedure TTestVclLogVerbFilter.TestFreeFormOfViewer_FilterForgetsIt;
VAR
  ViewerForm: TForm;
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FForm);   { Freed by FForm }
  ViewerForm:= TForm.CreateNew(NIL);       { Never shown }
  TRY
    Filter.Log:= TLogViewer.Create(ViewerForm);
    Assert.IsNotNull(Filter.Log, 'Connected');
  FINALLY
    FreeAndNil(ViewerForm);
  END;

  Assert.IsTrue(Filter.Log = NIL, 'The filter must forget the viewer that went with its form');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestVclLogVerbFilter);

end.
