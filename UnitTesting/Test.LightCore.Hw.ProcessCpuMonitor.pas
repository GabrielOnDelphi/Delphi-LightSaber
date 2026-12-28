unit Test.LightCore.Hw.ProcessCpuMonitor;

{=============================================================================================================
   Unit tests for LightCore.Hw.ProcessCpuMonitor.pas
   Tests TProcessListMonitor against the CPU time this test process really uses.

   Note:
     - Test_Sample_AllCoresBusy_ThisProcessTopsTheList keeps every logical processor busy for 600 ms, so the machine stutters briefly.
     - The whole fixture is compiled only when MSWINDOWS is defined, because off Windows LightCore.Hw.ProcessCpuMonitor declares nothing.
=============================================================================================================}

interface

{$IFDEF MSWINDOWS}
uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Winapi.Windows,
  LightCore.Hw.ProcessCpuMonitor;

type
  [TestFixture]
  TTestProcessCpuMonitor = class
  public
    [Test]
    procedure Test_Sample_FirstCall_ListsRamButNoCpu;

    [Test]
    procedure Test_Sample_AllCoresBusy_ThisProcessTopsTheList;
  end;
{$ENDIF}

implementation
{$IFDEF MSWINDOWS}


{ Keeps the calling thread busy for at least DurationMs. }
procedure BurnCpu(DurationMs: Cardinal);
VAR
  Start: UInt64;
begin
  Start:= GetTickCount64;
  while GetTickCount64 - Start < DurationMs do ;
end;


procedure TTestProcessCpuMonitor.Test_Sample_FirstCall_ListsRamButNoCpu;
VAR
  Monitor: TProcessListMonitor;
begin
  Monitor:= TProcessListMonitor.Create;
  TRY
    Monitor.Sample;
    Assert.AreEqual(0, Monitor.TopCpuCount, 'The first Sample has no previous cycle count, so it must list no CPU entry');
    Assert.IsTrue(Monitor.TopRamCount > 0, 'The first Sample must already list the processes by RAM');
  FINALLY
    FreeAndNil(Monitor);
  END;
end;


{ One thread per logical processor stays busy between two samples of a new monitor. Returns the top entry of the CPU list. }
function MeasureAllCoresBusy(OUT Top: RProcessInfo): Boolean;
VAR
  Monitor: TProcessListMonitor;
  Workers: array of TThread;
  i: Integer;
begin
  Monitor:= TProcessListMonitor.Create;
  TRY
    Monitor.Sample;

    { Above normal priority, so that threads of normal priority in other programs (compilers that run at the same time) wait while the workers run }
    SetLength(Workers, CPUCount);
    for i:= 0 to High(Workers) do
      begin
        Workers[i]:= TThread.CreateAnonymousThread(procedure begin BurnCpu(600); end);
        Workers[i].FreeOnTerminate:= FALSE;
        Workers[i].Priority:= tpHigher;
        Workers[i].Start;
      end;
    for i:= 0 to High(Workers) do
      begin
        Workers[i].WaitFor;
        FreeAndNil(Workers[i]);
      end;

    Monitor.Sample;

    Result:= Monitor.TopCpuCount > 0;
    if Result
    then Top:= Monitor.GetTopCpu(0);
  FINALLY
    FreeAndNil(Monitor);
  END;
end;


{ This process uses nearly the whole CPU between the two samples.
  CpuPercent is normalised to all processors, so it must be high but never above 100.
  A busy PC can still preempt the workers now and then, so a measurement is repeated up to 3 times; a broken CpuPercent fails all 3. }
procedure TTestProcessCpuMonitor.Test_Sample_AllCoresBusy_ThisProcessTopsTheList;
CONST
  ATTEMPTS = 3;
VAR
  Top: RProcessInfo;
  OwnName: string;
  Attempt: Integer;
  Listed, Passed: Boolean;
begin
  OwnName:= ChangeFileExt(ExtractFileName(ParamStr(0)), '');
  for Attempt:= 1 to ATTEMPTS do
    begin
      Listed:= MeasureAllCoresBusy(Top);
      Passed:= Listed AND SameText(OwnName, Top.Name) AND (Top.CpuPercent > 50) AND (Top.CpuPercent <= 100);
      if Passed then BREAK;
    end;

  Assert.IsTrue(Listed, 'The second Sample must list processes by CPU');
  Assert.IsTrue(SameText(OwnName, Top.Name), 'This busy process should top the CPU list, but the top is ' + Top.Name);
  Assert.IsTrue(Top.CpuPercent > 50,   'All processors were busy for most of the interval, got ' + FloatToStr(Top.CpuPercent));
  Assert.IsTrue(Top.CpuPercent <= 100, 'CpuPercent is normalised to all processors and must not pass 100, got ' + FloatToStr(Top.CpuPercent));
  Assert.IsTrue(Passed, 'No attempt passed');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestProcessCpuMonitor);
{$ENDIF}

end.
