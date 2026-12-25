unit Test.LightVcl.Common.Reports;

{=============================================================================================================
   Unit tests for LightVcl.Common.Reports.pas
=============================================================================================================}

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TTestVclReports = class
  public
    [Test]
    procedure TestGenerateHardwareRepTSL_NoMainForm_Raises;

    [Test]
    procedure TestGenerateWinPathRep_HasTheWindowsFolder;
  end;

implementation

uses
  System.SysUtils, System.Classes,
  Vcl.Forms,
  LightVcl.Common.Reports;


{ The report needs the main form (ScreenResApi), and this test program has none.
  The string list must not leak then. Only FastMM4 sees that: no Tests_LightVcl.Common_MemoryManager_EventLog.txt may appear beside the EXE }
procedure TTestVclReports.TestGenerateHardwareRepTSL_NoMainForm_Raises;
VAR
  Report: TStringList;
  Raised: string;
begin
  Assert.IsTrue(Application.MainForm = NIL, 'Precondition: no main form');

  Raised:= 'nothing';
  Report:= NIL;
  TRY
    TRY
      Report:= GenerateHardwareRepTSL;
    except
      on E: Exception do Raised:= E.Message;
    END;
  FINALLY
    FreeAndNil(Report);
  END;

  Assert.IsTrue(Pos('ScreenResApi: MainForm is nil', Raised) = 1, 'Raised: ' + Raised);
end;


procedure TTestVclReports.TestGenerateWinPathRep_HasTheWindowsFolder;
VAR WinFolder: string;
begin
  WinFolder:= GetEnvironmentVariable('WINDIR');
  Assert.IsTrue(WinFolder <> '', 'Precondition: Windows sets WINDIR');
  Assert.IsTrue(Pos(LowerCase(WinFolder), LowerCase(GenerateWinPathRep)) > 0, 'The report must name ' + WinFolder);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestVclReports);

end.
