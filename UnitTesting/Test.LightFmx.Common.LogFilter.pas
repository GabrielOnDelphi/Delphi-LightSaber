unit Test.LightFmx.Common.LogFilter;

{=============================================================================================================
   2026.05.05
   Unit tests for LightFmx.Common.LogFilter.pas
   Tests verbosity filter control functionality
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  FMX.Forms,
  FMX.Types,
  FMX.StdCtrls,
  LightCore.LogTypes;

type
  [TestFixture]
  TTestLogVerbFilter = class
  private
    FTestForm: TForm;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Constructor Tests }
    [Test]
    procedure TestCreate_InitializesTrackBar;

    [Test]
    procedure TestCreate_DefaultProperties;

    [Test]
    procedure TestCreate_DefaultDimensions;

    { Verbosity Tests }
    [Test]
    procedure TestVerbosity_SetAndGet;

    [Test]
    procedure TestVerbosity_AllLevels;

    { ShowDebugMsg Tests }
    [Test]
    procedure TestShowDebugMsg_DefaultFalse;

    [Test]
    procedure TestShowDebugMsg_EnablesDebugLevel;

    [Test]
    procedure TestShowDebugMsg_DisablesDebugLevel;

    { TrackBar Configuration Tests }
    [Test]
    procedure TestTrackBar_HasCorrectRange;

    [Test]
    procedure TestTrackBar_HasName;

    { Log Property Tests }
    [Test]
    procedure TestLog_DefaultNil;

    [Test]
    procedure TestLog_AssignSyncsVerbosity;

    [Test]
    procedure TestLog_AssignRegistersFilter;

    { One control is freed before the other. OtherOwner = the freed control does not belong to the form of the other one }
    [Test]
    [TestCase('SameOwner' , 'False')]
    [TestCase('OtherOwner', 'True')]
    procedure TestFreeViewer_FilterForgetsIt(OtherOwner: Boolean);

    [Test]
    [TestCase('SameOwner' , 'False')]
    [TestCase('OtherOwner', 'True')]
    procedure TestFreeFilter_ViewerForgetsIt(OtherOwner: Boolean);
  end;

implementation

uses
  LightFmx.Common.LogFilter, LightFmx.Common.LogViewer;


procedure TTestLogVerbFilter.Setup;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.ClientWidth:= 400;
  FTestForm.ClientHeight:= 300;
end;


procedure TTestLogVerbFilter.TearDown;
begin
  FreeAndNil(FTestForm);
end;


{ Constructor Tests }

procedure TTestLogVerbFilter.TestCreate_InitializesTrackBar;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    Assert.IsNotNull(Filter.TrackBar, 'TrackBar should be initialized');
  finally
    FreeAndNil(Filter);
  end;
end;


procedure TTestLogVerbFilter.TestCreate_DefaultProperties;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    Assert.IsFalse(Filter.ShowDebugMsg, 'ShowDebugMsg should default to False');
    Assert.IsNull(Filter.Log, 'Log should be nil by default');
  finally
    FreeAndNil(Filter);
  end;
end;


procedure TTestLogVerbFilter.TestCreate_DefaultDimensions;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    { Constructor in LightFmx.Common.LogFilter.pas sets Width:=200, Height:=27. }
    Assert.AreEqual(Single(200), Filter.Width,  'Default width should be 200');
    Assert.AreEqual(Single(27),  Filter.Height, 'Default height should be 27');
  finally
    FreeAndNil(Filter);
  end;
end;


{ Verbosity Tests }

procedure TTestLogVerbFilter.TestVerbosity_SetAndGet;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;

    Filter.Verbosity:= lvWarnings;
    Assert.AreEqual(lvWarnings, Filter.Verbosity, 'Verbosity should be set to lvWarnings');

    Filter.Verbosity:= lvErrors;
    Assert.AreEqual(lvErrors, Filter.Verbosity, 'Verbosity should be set to lvErrors');
  finally
    FreeAndNil(Filter);
  end;
end;


procedure TTestLogVerbFilter.TestVerbosity_AllLevels;
var
  Filter: TLogVerbFilter;
  Level: TLogVerbLvl;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    Filter.ShowDebugMsg:= TRUE;  { Enable debug level access }

    { Test all verbosity levels can be set and retrieved }
    for Level:= Low(TLogVerbLvl) to High(TLogVerbLvl) do
      begin
        Filter.Verbosity:= Level;
        Assert.AreEqual(Level, Filter.Verbosity, 'Verbosity level ' + Verbosity2String(Level) + ' should round-trip');
      end;
  finally
    FreeAndNil(Filter);
  end;
end;


{ ShowDebugMsg Tests }

procedure TTestLogVerbFilter.TestShowDebugMsg_DefaultFalse;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    Assert.IsFalse(Filter.ShowDebugMsg, 'ShowDebugMsg should default to False');
    Assert.AreEqual(Double(1), Filter.TrackBar.Min, 'TrackBar.Min should be 1 when ShowDebugMsg is False');
  finally
    FreeAndNil(Filter);
  end;
end;


procedure TTestLogVerbFilter.TestShowDebugMsg_EnablesDebugLevel;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;

    Filter.ShowDebugMsg:= TRUE;

    Assert.IsTrue(Filter.ShowDebugMsg, 'ShowDebugMsg should be True');
    Assert.AreEqual(Double(0), Filter.TrackBar.Min, 'TrackBar.Min should be 0 when ShowDebugMsg is True');
  finally
    FreeAndNil(Filter);
  end;
end;


procedure TTestLogVerbFilter.TestShowDebugMsg_DisablesDebugLevel;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;

    Filter.ShowDebugMsg:= TRUE;
    Filter.ShowDebugMsg:= FALSE;

    Assert.IsFalse(Filter.ShowDebugMsg, 'ShowDebugMsg should be False');
    Assert.AreEqual(Double(1), Filter.TrackBar.Min, 'TrackBar.Min should be 1 when ShowDebugMsg is False');
  finally
    FreeAndNil(Filter);
  end;
end;


{ TrackBar Configuration Tests }

procedure TTestLogVerbFilter.TestTrackBar_HasCorrectRange;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;

    Assert.AreEqual(Double(1), Filter.TrackBar.Min, 'TrackBar.Min should be 1 by default');
    Assert.AreEqual(Double(Ord(High(TLogVerbLvl))), Filter.TrackBar.Max, 'TrackBar.Max should match highest verbosity level');
  finally
    FreeAndNil(Filter);
  end;
end;


procedure TTestLogVerbFilter.TestTrackBar_HasName;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    Assert.AreEqual('VerbosityTrackbar', Filter.TrackBar.Name, 'TrackBar should have name for INI file saving');
  finally
    FreeAndNil(Filter);
  end;
end;


{ Log Property Tests }

procedure TTestLogVerbFilter.TestLog_DefaultNil;
var
  Filter: TLogVerbFilter;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    Assert.IsNull(Filter.Log, 'Log should be nil by default');
  finally
    FreeAndNil(Filter);
  end;
end;


procedure TTestLogVerbFilter.TestLog_AssignSyncsVerbosity;
var
  Filter: TLogVerbFilter;
  LogViewer: TLogViewer;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    LogViewer.Parent:= FTestForm;

    { Set LogViewer to a specific verbosity before assigning }
    LogViewer.Verbosity:= lvWarnings;

    { Assign Log to Filter }
    Filter.Log:= LogViewer;

    { Filter should sync to LogViewer's verbosity }
    Assert.AreEqual(lvWarnings, Filter.Verbosity, 'Filter verbosity should sync to LogViewer verbosity on assignment');
  finally
    FreeAndNil(Filter);
    FreeAndNil(LogViewer);
  end;
end;


procedure TTestLogVerbFilter.TestLog_AssignRegistersFilter;
var
  Filter: TLogVerbFilter;
  LogViewer: TLogViewer;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);
  LogViewer:= TLogViewer.Create(FTestForm);
  try
    Filter.Parent:= FTestForm;
    LogViewer.Parent:= FTestForm;

    { Assign Log to Filter }
    Filter.Log:= LogViewer;

    { Changing LogViewer verbosity should update Filter's trackbar }
    LogViewer.Verbosity:= lvErrors;

    { The bidirectional link should sync verbosity }
    Assert.AreEqual(lvErrors, Filter.Verbosity, 'Filter should stay in sync when LogViewer verbosity changes');
  finally
    FreeAndNil(Filter);
    FreeAndNil(LogViewer);
  end;
end;


procedure TTestLogVerbFilter.TestFreeViewer_FilterForgetsIt(OtherOwner: Boolean);
var
  Filter: TLogVerbFilter;
  Viewer: TLogViewer;
begin
  Filter:= TLogVerbFilter.Create(FTestForm);   { Freed by FTestForm }
  if OtherOwner
  then Viewer:= TLogViewer.Create(NIL)
  else Viewer:= TLogViewer.Create(FTestForm);
  try
    Filter.Log:= Viewer;
    Assert.IsTrue(Filter.Log = Viewer, 'Connected');
  finally
    FreeAndNil(Viewer);
  end;

  Assert.IsTrue(Filter.Log = NIL, 'The filter must forget the freed viewer');

  Filter.Verbosity:= lvErrors;                 { The user moves the trackbar }
  Assert.AreEqual(lvErrors, Filter.Verbosity, 'The filter still works');
end;


{ The viewer keeps the filter in a private field. If it still held the freed filter, the last write would use freed memory,
  which FastMM4 (FullDebugMode, Debug config) has overwritten, so the test ends with an error }
procedure TTestLogVerbFilter.TestFreeFilter_ViewerForgetsIt(OtherOwner: Boolean);
var
  Filter: TLogVerbFilter;
  Viewer: TLogViewer;
begin
  Viewer:= TLogViewer.Create(FTestForm);       { Freed by FTestForm }
  if OtherOwner
  then Filter:= TLogVerbFilter.Create(NIL)
  else Filter:= TLogVerbFilter.Create(FTestForm);
  try
    Filter.Log:= Viewer;
    Viewer.Verbosity:= lvWarnings;
    Assert.AreEqual(lvWarnings, Filter.Verbosity, 'Connected: the filter follows the viewer');
  finally
    FreeAndNil(Filter);
  end;

  Viewer.Verbosity:= lvErrors;
  Assert.AreEqual(lvErrors, Viewer.Verbosity, 'The viewer still works');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLogVerbFilter);

end.
