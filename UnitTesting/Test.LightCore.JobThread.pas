UNIT Test.LightCore.JobThread;

{=============================================================================================================
   Unit tests for LightCore.JobThread.pas

   A test must not wait with WaitFor: called in the main thread, WaitFor runs the queued calls itself.
   So waitForEnd waits for the thread handle, and the test decides with runQueue when the queued call runs.
   An exception of a queued call goes to ApplicationHandleException, which would show a message box: runQueue collects its text instead.
=============================================================================================================}

INTERFACE
{$IFDEF MSWINDOWS}

USES
  Winapi.Windows, System.SysUtils, System.Classes,
  DUnitX.TestFramework,
  LightCore.JobThread;

TYPE
  [TestFixture]
  TTestJobThread = class
  private
    FFaults: string;                { Class and message of each exception that a queued call raised }
    procedure caught(Sender: TObject);
    procedure waitForEnd(Thread: TJobThread);
    procedure runQueue;
  public
    [Setup]
    procedure Setup;

    [Test] procedure TestWork_RunsInTheThread_DoneInTheMainThread;
    [Test] procedure TestFreedBeforeDelivery_JobIsFreed_DoneIsNotCalled;
    [Test] procedure TestDetach_DoneIsNotCalled;
    [Test] procedure TestDestroy_CancelsTheWork;
    [Test] procedure TestWorkRaises_DoneGetsNil_ThenTheExceptionIsRaised;
    [Test] procedure TestWorkRaises_DoneRaisesToo_ItsExceptionGoesOn;
    [Test] procedure TestWorkRaises_FreedBeforeDelivery_ExceptionIsFreed;
    [Test] procedure TestDone_MayFreeTheThread;
    [Test] procedure TestFreedByAnEarlierQueuedCall_DoesNothing;
  end;

  { Each job waits in the thread for FGate, so a test decides when it ends }
  [TestFixture]
  TTestJobRunner = class
  private
    FFaults : string;
    FGate   : THandle;              { Open: the work may end }
    FBegan  : THandle;              { The work has begun. TThread never runs the work of a thread that is terminated before that }
    FRunners: TJobRunners;
    FRunner : TJobRunner;
    FDone   : Integer;              { Calls of OnDone }
    procedure caught(Sender: TObject);
    procedure deliver(Expected: Integer);
    function  startJob: Boolean;
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;

    [Test] procedure TestBusy_FromStartUntilDone;
    [Test] procedure TestStart_WhileBusy_RefusesAndFreesTheJob;
    [Test] procedure TestDone_MayStartTheNextJob;
    [Test] procedure TestWorkRaises_NotBusyAnyMore_DoneGetsNil;
    [Test] procedure TestCancel_NoDone_StartsAgain;
    [Test] procedure TestStop_CancelledSaysTrue_NoDone_NoNewStart;
    [Test] procedure TestStop_DoesNotWait;
    [Test] procedure TestFreeRunners_StopsAllBeforeTheFirstWait;
  end;
{$ENDIF}


IMPLEMENTATION
{$IFDEF MSWINDOWS}

TYPE
  { Counts how many of them were freed }
  EWorkFault = class(Exception)
  public
    class var Freed: Integer;
    destructor Destroy; override;
  end;

  EDoneFault = class(Exception);

  { Counts how many of them were freed }
  TProbe = class
  public
    ThreadID: TThreadID;
    class var Freed: Integer;
    destructor Destroy; override;
  end;


destructor EWorkFault.Destroy;
begin
  Inc(Freed);
  inherited;
end;


destructor TProbe.Destroy;
begin
  Inc(Freed);
  inherited;
end;


procedure TTestJobThread.Setup;
begin
  CheckSynchronize;                 { Nothing of an earlier test may wait }
  FFaults:= '';
  TProbe.Freed:= 0;
  EWorkFault.Freed:= 0;
end;


{ Sender may be a freed thread: it is not touched }
procedure TTestJobThread.caught(Sender: TObject);
begin
  FFaults:= FFaults + ExceptObject.ClassName + ': ' + Exception(ExceptObject).Message + ';';
end;


procedure TTestJobThread.waitForEnd(Thread: TJobThread);
begin
  Assert.AreEqual(Cardinal(WAIT_OBJECT_0), Cardinal(WaitForSingleObject(Thread.Handle, 5000)), 'the thread ends');
end;


procedure TTestJobThread.runQueue;
VAR OldHandler: procedure(Sender: TObject) of object;
begin
  OldHandler:= ApplicationHandleException;
  ApplicationHandleException:= caught;
  TRY
    CheckSynchronize;
  FINALLY
    ApplicationHandleException:= OldHandler;
  END;
end;


procedure TTestJobThread.TestWork_RunsInTheThread_DoneInTheMainThread;
VAR
  Thread: TJobThread;
  Probe, Got: TObject;
  WorkThread, DoneThread: TThreadID;
begin
  Got       := NIL;
  DoneThread:= 0;
  Probe     := TProbe.Create;
  Thread:= TJobThread.Create(Probe,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
      TProbe(Job).ThreadID:= GetCurrentThreadId;
    end,
    procedure(Job: TObject)
    begin
      Got       := Job;
      DoneThread:= GetCurrentThreadId;
    end);
  TRY
    waitForEnd(Thread);
    Assert.IsTrue(Got = NIL, 'nothing is delivered before the main thread handles its queue');
    runQueue;
    Assert.IsTrue(Got = Probe, 'OnDone gets the job');
    Assert.AreEqual(MainThreadID, DoneThread);
    WorkThread:= TProbe(Probe).ThreadID;
    Assert.AreEqual(Thread.ThreadID, WorkThread);
  FINALLY
    FreeAndNil(Thread);
  END;
  Assert.AreEqual(0, TProbe.Freed, 'OnDone owns the job now, not the thread');
  FreeAndNil(Probe);
  Assert.AreEqual('', FFaults);
end;


procedure TTestJobThread.TestFreedBeforeDelivery_JobIsFreed_DoneIsNotCalled;
VAR
  Thread: TJobThread;
  Calls: Integer;
begin
  Calls:= 0;
  Thread:= TJobThread.Create(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
    end,
    procedure(Job: TObject)
    begin
      Inc(Calls);
      FreeAndNil(Job);
    end);
  waitForEnd(Thread);
  FreeAndNil(Thread);
  Assert.AreEqual(1, TProbe.Freed, 'the thread frees a job that nobody took');
  runQueue;
  Assert.AreEqual(0, Calls);
  Assert.AreEqual('', FFaults);
end;


{ The thread lives on, only its owner is gone }
procedure TTestJobThread.TestDetach_DoneIsNotCalled;
VAR
  Thread: TJobThread;
  Calls: Integer;
begin
  Calls:= 0;
  Thread:= TJobThread.Create(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
    end,
    procedure(Job: TObject)
    begin
      Inc(Calls);
      FreeAndNil(Job);
    end);
  TRY
    waitForEnd(Thread);
    Thread.Detach;
    runQueue;
    Assert.AreEqual(0, Calls);
    Assert.AreEqual(0, TProbe.Freed, 'the thread still owns the job');
  FINALLY
    FreeAndNil(Thread);
  END;
  Assert.AreEqual(1, TProbe.Freed);
end;


{ The work runs until Cancelled says TRUE, for 5 seconds at most }
procedure TTestJobThread.TestDestroy_CancelsTheWork;
VAR
  Thread: TJobThread;
  Started: THandle;
  FirstAnswer, LastAnswer: Boolean;
begin
  FirstAnswer:= TRUE;
  LastAnswer := FALSE;
  Started:= CreateEvent(NIL, TRUE, FALSE, NIL);
  TRY
    Thread:= TJobThread.Create(TProbe.Create,
      procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
      VAR i: Integer;
      begin
        FirstAnswer:= Cancelled();
        SetEvent(Started);
        for i:= 1 to 500 do
         begin
          LastAnswer:= Cancelled();
          if LastAnswer then EXIT;
          Sleep(10);
         end;
      end,
      procedure(Job: TObject)
      begin
        FreeAndNil(Job);
      end);
    Assert.AreEqual(Cardinal(WAIT_OBJECT_0), Cardinal(WaitForSingleObject(Started, 5000)), 'the work starts');
    Thread.Detach;
    FreeAndNil(Thread);
  FINALLY
    CloseHandle(Started);
  END;
  Assert.IsFalse(FirstAnswer, 'not cancelled while the thread lives');
  Assert.IsTrue(LastAnswer, 'the destructor cancels the work');
  Assert.AreEqual(1, TProbe.Freed);
end;


procedure TTestJobThread.TestWorkRaises_DoneGetsNil_ThenTheExceptionIsRaised;
VAR
  Thread: TJobThread;
  Order: string;
begin
  Order:= '';
  Thread:= TJobThread.Create(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
      raise EWorkFault.Create('no paper');
    end,
    procedure(Job: TObject)
    begin
      if Job = NIL
      then Order:= Order + 'done with NIL,'
      else Order:= Order + 'done with a job,';
      Order:= Order + 'faults so far: ' + FFaults;
    end);
  TRY
    waitForEnd(Thread);
    runQueue;
    Assert.AreEqual('done with NIL,faults so far: ', Order);
    Assert.AreEqual('EWorkFault: no paper;', FFaults);
  FINALLY
    FreeAndNil(Thread);
  END;
  Assert.AreEqual(1, TProbe.Freed, 'the job of the failed work');
end;


procedure TTestJobThread.TestWorkRaises_DoneRaisesToo_ItsExceptionGoesOn;
VAR Thread: TJobThread;
begin
  Thread:= TJobThread.Create(NIL,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
      raise EWorkFault.Create('first');
    end,
    procedure(Job: TObject)
    begin
      raise EDoneFault.Create('second');
    end);
  TRY
    waitForEnd(Thread);
    runQueue;
    Assert.AreEqual('EDoneFault: second;', FFaults);
    Assert.AreEqual(1, EWorkFault.Freed, 'the exception of the work');
  FINALLY
    FreeAndNil(Thread);
  END;
end;


procedure TTestJobThread.TestWorkRaises_FreedBeforeDelivery_ExceptionIsFreed;
VAR
  Thread: TJobThread;
  Called: Integer;
begin
  Called:= 0;
  Thread:= TJobThread.Create(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
      raise EWorkFault.Create('no paper');
    end,
    procedure(Job: TObject)
    begin
      Inc(Called);
    end);
  waitForEnd(Thread);
  Thread.Detach;                    { The destructor may run the queued call }
  FreeAndNil(Thread);
  runQueue;
  Assert.AreEqual(0, Called);
  Assert.AreEqual(1, EWorkFault.Freed, 'the exception of the work');
  Assert.AreEqual(1, TProbe.Freed, 'the job');
  Assert.AreEqual('', FFaults);
end;


procedure TTestJobThread.TestDone_MayFreeTheThread;
VAR Thread: TJobThread;
begin
  Thread:= TJobThread.Create(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
    end,
    procedure(Job: TObject)
    begin
      FreeAndNil(Thread);
      FreeAndNil(Job);
    end);
  waitForEnd(Thread);
  runQueue;
  Assert.IsTrue(Thread = NIL, 'OnDone was called');
  Assert.AreEqual(1, TProbe.Freed, 'freed once: by OnDone, not by the thread');
  Assert.AreEqual('', FFaults);
end;


{ Both calls wait in the list that CheckSynchronize has already taken away, so the destructor of TThread cannot drop the second one }
procedure TTestJobThread.TestFreedByAnEarlierQueuedCall_DoesNothing;
VAR
  First, Second: TJobThread;
  FirstDone, SecondDone: Integer;
begin
  FirstDone := 0;
  SecondDone:= 0;
  First     := NIL;
  Second    := NIL;
  TRY
    First:= TJobThread.Create(TProbe.Create,
      procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
      begin
      end,
      procedure(Job: TObject)
      begin
        Inc(FirstDone);
        FreeAndNil(Job);
        FreeAndNil(Second);
      end);
    waitForEnd(First);

    Second:= TJobThread.Create(TProbe.Create,
      procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
      begin
      end,
      procedure(Job: TObject)
      begin
        Inc(SecondDone);
        FreeAndNil(Job);
      end);
    waitForEnd(Second);

    runQueue;
    Assert.AreEqual(1, FirstDone);
    Assert.IsTrue(Second = NIL, 'freed by the first call');
    Assert.AreEqual(0, SecondDone);
    Assert.AreEqual('', FFaults, 'the waiting call used the freed thread');
  FINALLY
    FreeAndNil(Second);
    FreeAndNil(First);
  END;
  Assert.AreEqual(2, TProbe.Freed);
end;


{ TTestJobRunner }

procedure TTestJobRunner.Setup;
begin
  CheckSynchronize;                 { Nothing of an earlier test may wait }
  FFaults:= '';
  FDone  := 0;
  TProbe.Freed    := 0;
  EWorkFault.Freed:= 0;
  FGate   := CreateEvent(NIL, TRUE, FALSE, NIL);
  FBegan  := CreateEvent(NIL, TRUE, FALSE, NIL);
  FRunners:= TJobRunners.Create;
  FRunner := FRunners.Add;
end;


procedure TTestJobRunner.TearDown;
begin
  SetEvent(FGate);                  { A failed test can leave a job that waits }
  FreeAndNil(FRunners);
  CloseHandle(FGate);
  CloseHandle(FBegan);
end;


{ Sender may be a freed thread: it is not touched }
procedure TTestJobRunner.caught(Sender: TObject);
begin
  FFaults:= FFaults + ExceptObject.ClassName + ': ' + Exception(ExceptObject).Message + ';';
end;


{ Handles the queue until OnDone was called Expected times, at most 5 seconds }
procedure TTestJobRunner.deliver(Expected: Integer);
VAR
  OldHandler: procedure(Sender: TObject) of object;
  Limit: UInt64;
begin
  OldHandler:= ApplicationHandleException;
  ApplicationHandleException:= caught;
  TRY
    Limit:= GetTickCount64 + 5000;
    while (FDone < Expected) AND (GetTickCount64 < Limit) do
      CheckSynchronize(10);
  FINALLY
    ApplicationHandleException:= OldHandler;
  END;
  Assert.AreEqual(Expected, FDone, 'calls of OnDone');
end;


function TTestJobRunner.startJob: Boolean;
begin
  Result:= FRunner.Start(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
      while (WaitForSingleObject(FGate, 5) = WAIT_TIMEOUT) AND NOT Cancelled() do;
    end,
    procedure(Job: TObject)
    begin
      Inc(FDone);
      FreeAndNil(Job);
    end);
end;


procedure TTestJobRunner.TestBusy_FromStartUntilDone;
VAR BusyInDone: Boolean;
begin
  Assert.IsFalse(FRunner.Busy);
  Assert.IsFalse(FRunner.WasStarted);
  BusyInDone:= TRUE;
  Assert.IsTrue(FRunner.Start(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
      WaitForSingleObject(FGate, 5000);
    end,
    procedure(Job: TObject)
    begin
      BusyInDone:= FRunner.Busy;
      Inc(FDone);
      FreeAndNil(Job);
    end));
  Assert.IsTrue(FRunner.Busy);
  SetEvent(FGate);
  Sleep(50);
  Assert.IsTrue(FRunner.Busy, 'the work has ended, but nothing is delivered yet');
  deliver(1);
  Assert.IsFalse(BusyInDone, 'OnDone sees a free runner');
  Assert.IsFalse(FRunner.Busy);
  Assert.IsTrue(FRunner.WasStarted);
  Assert.AreEqual(1, TProbe.Freed);
end;


procedure TTestJobRunner.TestStart_WhileBusy_RefusesAndFreesTheJob;
begin
  Assert.IsTrue(startJob);
  Assert.IsFalse(startJob, 'one runs');
  Assert.AreEqual(1, TProbe.Freed, 'the refused job');
  Assert.IsTrue(FRunner.Busy, 'the first one goes on');
  SetEvent(FGate);
  deliver(1);
  Assert.AreEqual(2, TProbe.Freed);
end;


procedure TTestJobRunner.TestDone_MayStartTheNextJob;
VAR Again: Boolean;
begin
  Again:= FALSE;
  SetEvent(FGate);
  FRunner.Start(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
    end,
    procedure(Job: TObject)
    begin
      Inc(FDone);
      FreeAndNil(Job);
      Again:= startJob;             { Frees the thread that delivers now }
    end);
  deliver(2);
  Assert.IsTrue(Again);
  Assert.IsFalse(FRunner.Busy);
  Assert.AreEqual(2, TProbe.Freed);
  Assert.AreEqual('', FFaults);
end;


procedure TTestJobRunner.TestWorkRaises_NotBusyAnyMore_DoneGetsNil;
VAR GotNil: Boolean;
begin
  GotNil:= FALSE;
  FRunner.Start(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
      raise EWorkFault.Create('no paper');
    end,
    procedure(Job: TObject)
    begin
      GotNil:= Job = NIL;
      Inc(FDone);
    end);
  deliver(1);
  Assert.IsTrue(GotNil);
  Assert.IsFalse(FRunner.Busy);
  Assert.AreEqual('EWorkFault: no paper;', FFaults, 'the exception is not lost');
  SetEvent(FGate);
  Assert.IsTrue(startJob, 'the next job runs');
  deliver(2);
end;


procedure TTestJobRunner.TestCancel_NoDone_StartsAgain;
begin
  startJob;
  FRunner.Cancel;                   { The gate is closed: only Cancelled can end the work }
  Assert.IsFalse(FRunner.Busy);
  Assert.IsFalse(FRunner.WasStarted);
  Assert.AreEqual(1, TProbe.Freed);
  CheckSynchronize;
  Assert.AreEqual(0, FDone, 'the result is dropped');
  SetEvent(FGate);
  Assert.IsTrue(startJob);
  deliver(1);
end;


procedure TTestJobRunner.TestStop_CancelledSaysTrue_NoDone_NoNewStart;
VAR SawCancel: Boolean;
begin
  SawCancel:= FALSE;
  FRunner.Start(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    VAR Limit: UInt64;
    begin
      SetEvent(FBegan);
      Limit:= GetTickCount64 + 5000;
      while NOT Cancelled() AND (GetTickCount64 < Limit) do Sleep(1);
      SawCancel:= Cancelled();
    end,
    procedure(Job: TObject)
    begin
      Inc(FDone);
      FreeAndNil(Job);
    end);
  WaitForSingleObject(FBegan, 5000);
  FRunner.Stop;
  FRunner.Stop;                     { The end of the Windows session, then the destructor of the form }
  Assert.IsFalse(startJob, 'stopped for good');
  Assert.AreEqual(1, TProbe.Freed, 'the refused job');
  FreeAndNil(FRunners);
  CheckSynchronize;
  Assert.IsTrue(SawCancel);
  Assert.AreEqual(0, FDone);
  Assert.AreEqual(2, TProbe.Freed);
end;


{ Work that never asks Cancelled: Stop returns at once, and freeing waits for its end }
procedure TTestJobRunner.TestStop_DoesNotWait;
VAR Finished: Boolean;
begin
  Finished:= FALSE;
  FRunner.Start(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
      SetEvent(FBegan);
      WaitForSingleObject(FGate, 5000);
      Finished:= TRUE;
    end,
    procedure(Job: TObject)
    begin
      Inc(FDone);
      FreeAndNil(Job);
    end);
  WaitForSingleObject(FBegan, 5000);
  FRunners.StopAll;
  Assert.IsFalse(Finished, 'the gate is closed, so a Stop that waits would come back after the end of the work');
  SetEvent(FGate);
  FreeAndNil(FRunners);
  Assert.IsTrue(Finished, 'the work was not cut short');
  Assert.AreEqual(0, FDone);
end;


{ The result of the second runner waits in the queue while the first one is freed. That wait runs the queue. }
procedure TTestJobRunner.TestFreeRunners_StopsAllBeforeTheFirstWait;
VAR Second: TJobRunner;
begin
  startJob;
  Second:= FRunners.Add;
  Second.Start(TProbe.Create,
    procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)
    begin
    end,
    procedure(Job: TObject)
    begin
      Inc(FDone);
      FreeAndNil(Job);
    end);
  Sleep(50);
  FreeAndNil(FRunners);
  CheckSynchronize;
  Assert.AreEqual(0, FDone);
  Assert.AreEqual(2, TProbe.Freed);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestJobThread);
  TDUnitX.RegisterTestFixture(TTestJobRunner);
{$ENDIF}

end.
