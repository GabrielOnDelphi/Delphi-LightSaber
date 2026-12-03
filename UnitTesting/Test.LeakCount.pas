UNIT Test.LeakCount;

{=============================================================================================================
   2026.12.03
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Counts the bytes each test leaves allocated, so a leak is reported with the name of its test.

   DUnitX asks a service IMemoryLeakMonitor before and after the Setup, the test and the TearDown of every test.
   Its default monitor (DUnitX.MemoryLeakMonitor.Default.pas) returns 0 for every measurement, so the line "Tests Leaked" is always 0.
   DUnitX's own FastMM4 monitor (DUnitX.MemoryLeakMonitor.FastMM4.pas) cannot be used here, for two reasons:
     it registers itself only when USE_FASTMM4_LEAK_MONITOR is defined in DUnitX.MemoryLeaks.inc, a file of Delphi;
     and it calls System.GetMemoryManagerState, which walks the pools of Delphi's built-in memory manager (getmem.inc).
     Once FastMM4 has replaced that memory manager, those pools stay empty, so every measurement would be 0 again.
   TLeakCounter uses the same arithmetic, but asks FastMM4.GetMemoryManagerState, which walks FastMM4's own pools.

   RegisterLeakCounter replaces the default monitor: TDUnitXServiceLocator.InternalRegisterType re-initializes an existing registration that is not a singleton.
   The runner asks for a new monitor for every test (DUnitX.TestRunner.pas, TDUnitXTestRunner.ExecuteTests).
   A test whose Setup + test + TearDown leave a non-zero sum is recorded as MemoryLeak, not as Pass, and the run then reports "not all passed".
   A negative sum (a test that frees memory allocated before it) is reported too.

   Debug only: it needs FastMM4, which the test .dpr links only in the Debug build.
=============================================================================================================}

{$IFNDEF DEBUG}
  {$MESSAGE FATAL 'Test.LeakCount needs FastMM4, which the test projects link only in the Debug build.'}
{$ENDIF}
{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'Test.LeakCount needs FastMM4, which runs only on Windows.'}
{$ENDIF}

INTERFACE

procedure RegisterLeakCounter;


IMPLEMENTATION

USES
  FastMM4,
  System.SysUtils,
  DUnitX.TestFramework,
  DUnitX.ServiceLocator;


TYPE
  TLeakCounter = class(TInterfacedObject, IMemoryLeakMonitor)
  private
    PreSetupAllocation: Int64;
    PostSetupAllocation: Int64;
    PreTestAllocation: Int64;
    PostTestAllocation: Int64;
    PreTearDownAllocation: Int64;
    PostTearDownAllocation: Int64;
    class function memoryAllocated: Int64; static;
  public
    procedure PreSetup;
    procedure PostSetUp;
    procedure PreTest;
    procedure PostTest;
    procedure PreTearDown;
    procedure PostTearDown;

    function SetUpMemoryAllocated: Int64;
    function TearDownMemoryAllocated: Int64;
    function TestMemoryAllocated: Int64;
  end;


{ The bytes the program holds now, as DUnitX's FastMM4 monitor counts them, but from FastMM4's own pools }
class function TLeakCounter.memoryAllocated: Int64;
VAR
  State: FastMM4.TMemoryManagerState;
begin
  FastMM4.GetMemoryManagerState(State);
  Result:= Int64(State.TotalAllocatedMediumBlockSize) + Int64(State.TotalAllocatedLargeBlockSize);
  for VAR SmallBlock in State.SmallBlockTypeStates do
    Result:= Result + Int64(SmallBlock.UseableBlockSize) * Int64(SmallBlock.AllocatedBlockCount);
end;


procedure TLeakCounter.PreSetup;
begin
  PreSetupAllocation:= memoryAllocated;
end;


procedure TLeakCounter.PostSetUp;
begin
  PostSetupAllocation:= memoryAllocated;
end;


procedure TLeakCounter.PreTest;
begin
  PreTestAllocation:= memoryAllocated;
end;


procedure TLeakCounter.PostTest;
begin
  PostTestAllocation:= memoryAllocated;
end;


procedure TLeakCounter.PreTearDown;
begin
  PreTearDownAllocation:= memoryAllocated;
end;


procedure TLeakCounter.PostTearDown;
begin
  PostTearDownAllocation:= memoryAllocated;
end;


function TLeakCounter.SetUpMemoryAllocated: Int64;
begin
  Result:= PostSetupAllocation - PreSetupAllocation;
end;


function TLeakCounter.TearDownMemoryAllocated: Int64;
begin
  Result:= PostTearDownAllocation - PreTearDownAllocation;
end;


function TLeakCounter.TestMemoryAllocated: Int64;
begin
  Result:= PostTestAllocation - PreTestAllocation;
end;




{ Replaces DUnitX's default monitor (which always reports 0) with TLeakCounter.
  Raises when FastMM4 is not installed: its pools would then be empty and every count 0, which looks like a clean run. }
procedure RegisterLeakCounter;
begin
  if FastMM4.FastMM_GetInstallationState <> FastMM4.mmisInstalled
  then raise Exception.Create('RegisterLeakCounter: FastMM4 is not installed, so the leak count would always be 0');

  TDUnitXServiceLocator.DefaultContainer.RegisterType<IMemoryLeakMonitor>(
    function: IMemoryLeakMonitor
    begin
      Result:= TLeakCounter.Create;
    end);
end;


end.
