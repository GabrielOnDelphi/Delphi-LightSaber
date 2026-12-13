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
  Vcl.Forms,
  LightCore.LogTypes,
  LightVcl.Common.LogFilter;

type
  [TestFixture]
  TTestVclLogVerbFilter = class
  private
    FForm: TForm;
    function FindVerboLabel(Filter: TLogVerbFilter): TLabel;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestTrackBarChange_NoLog_UpdatesLabel;

    [Test]
    procedure TestTrackBarChange_NoLog_NoHandle_UpdatesLabel;
  end;

implementation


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


initialization
  TDUnitX.RegisterTestFixture(TTestVclLogVerbFilter);

end.
