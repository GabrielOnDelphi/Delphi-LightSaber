UNIT LightCore.JobThread;

{=============================================================================================================
   2026.12.30
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   TJobThread runs ONE piece of work off the main thread and hands the result to the main thread.

   How to use it:
     FThread:= TJobThread.Create(TMyJob.Create,
       procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>)      // In the thread: fills Job. Asks Cancelled now and then, and stops when it says TRUE
       begin
         TMyJob(Job).Run(Cancelled);
       end,
       procedure(Job: TObject)                                       // In the main thread: takes the result out and frees Job
       begin
         ...
       end);

   Who owns what:
     The thread owns Job until OnDone gets it. From then on OnDone owns it.
     A job that is never delivered is freed with the thread, also when Create raises.
     The caller owns the thread and frees it. OnDone may free it too.

   An exception of the work is not lost: OnDone gets NIL, and then the exception is raised again in the main thread, where the application shows or logs it.

   The end of a program or of a form:
     Call Detach, then free the thread. The destructor sets Terminated, so Cancelled answers TRUE, and waits until the work has ended.

   Main thread only: Create, Detach, Destroy. The program must handle queued calls, as every VCL and FMX program does; a console program calls CheckSynchronize.

--------------------------------------------------------------------------------------------------------------
   TJobRunner runs the same kind of job again and again, one at a time. It owns the thread and knows whether a job runs.
   TJobRunners owns all the runners of a form, and ends them together when the form closes.

   How to use them:
     FRunners:= TJobRunners.Create;
     FReader := FRunners.Add;                                        // FRunners owns it
     ...
     if FReader.Busy then EXIT;
     FReader.Start(TMyJob.Create, Work, OnDone);                     // Work and OnDone as in TJobThread. OnDone may call Start again
     ...
     FRunners.StopAll;                                               // The form closes: no OnDone comes any more, and Cancelled answers TRUE
     FreeAndNil(FRunners);                                           // Waits until the work of every runner has ended

   Work that must not be cut short (it writes a file) does not ask Cancelled: StopAll does not wait for it, FreeAndNil does.
   A job that StopAll meets before its thread has begun never runs (ThreadProc in System.Classes.pas).
   Main thread only.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, System.Generics.Collections;

TYPE
  TJobWork = reference to procedure(Job: TObject; CONST Cancelled: TFunc<Boolean>);
  TJobDone = reference to procedure(Job: TObject);   { Takes ownership of Job. Job = NIL when the work raised }

  TJobThread = class(TThread)
  private
    FJob    : TObject;
    FWork   : TJobWork;
    FOnDone : TJobDone;
    FFailure: TObject;           { The exception that the work raised. deliver raises it again in the main thread }
    FGone   : TArray<Boolean>;   { One item, shared with the queued call: TRUE = this object is freed }
    procedure deliver;
  protected
    procedure Execute; override;
  public
    constructor Create(Job: TObject; CONST Work: TJobWork; CONST OnDone: TJobDone);
    destructor  Destroy; override;
    procedure   Detach;          { After this call OnDone is never called. Call it before the owner of OnDone is freed }
  end;

  TJobRunner = class
  private
    FThread : TJobThread;        { Of the running job, or of the last one }
    FBusy   : Boolean;
    FStopped: Boolean;
  public
    destructor Destroy; override;                { Calls Cancel }
    { Takes ownership of Job. FALSE: a job runs, or Stop was called; Job is freed then, and OnDone is not called. Raises EThread when Windows gives no thread. }
    function  Start(Job: TObject; CONST Work: TJobWork; CONST OnDone: TJobDone): Boolean;
    procedure Cancel;                            { Ends the job, waits for it and drops its result. Start works again after it }
    procedure Stop;                              { For the end of the owner: as Cancel, but does not wait, and Start does nothing any more }
    function  WasStarted: Boolean;               { A job was started since Create or Cancel; it may have ended }
    property  Busy: Boolean read FBusy;          { From Start until just before OnDone. Stop leaves it as it is }
  end;

  TJobRunners = class
  private
    FList: TObjectList<TJobRunner>;
  public
    constructor Create;
    destructor  Destroy; override;               { Calls StopAll, then waits for every job }
    function    Add: TJobRunner;                 { This object owns it }
    procedure   StopAll;                         { Stops every runner before the first wait: a wait can run queued calls }
  end;


IMPLEMENTATION


constructor TJobThread.Create(Job: TObject; CONST Work: TJobWork; CONST OnDone: TJobDone);
begin
  { The fields are set BEFORE inherited Create: when TThread.Create raises EThread (BeginThread failed, System.Classes.pas, TThread.Create),
    the destructor runs and frees FJob, so the caller never frees Job itself. }
  FJob   := Job;
  FWork  := Work;
  FOnDone:= OnDone;
  SetLength(FGone, 1);
  inherited Create(FALSE);       { The thread starts in AfterConstruction }
  FreeOnTerminate:= FALSE;
end;


destructor TJobThread.Destroy;
begin
  inherited Destroy;             { Terminates and waits for Execute, and drops a deliver that is still queued }
  FGone[0]:= TRUE;               { Stops a deliver that it could not drop (see Execute). Not earlier: the wait above can still deliver }
  FreeAndNil(FJob);              { Never delivered: the owner detached and is going away }
  FreeAndNil(FFailure);          { Never delivered, for the same reason: there is nobody left to show it to }
end;


procedure TJobThread.Execute;
VAR Gone: TArray<Boolean>;
begin
  TRY
    FWork(FJob, function: Boolean begin Result:= Terminated; end);
  EXCEPT
    { Not swallowed: handed to the main thread, where deliver raises it again.
      Without this, TThread stores it in FatalException, where nobody sees it. }
    FFailure:= AcquireExceptionObject;
  END;
  { CheckSynchronize takes its whole list away before it runs it (System.Classes.pas). So while one queued call shows a message box,
    the destructor of TThread cannot find the calls that wait behind it. The array outlives this object. }
  Gone:= FGone;
  Queue(procedure begin if NOT Gone[0] then deliver; end);
end;


procedure TJobThread.deliver;
VAR
  OnDone : TJobDone;
  Job    : TObject;
  Failure: TObject;
begin
  { The local reference keeps the closure alive even if OnDone frees this thread object.
    After OnDone returns, nothing here touches Self. }
  OnDone:= FOnDone;
  if NOT Assigned(OnDone) then EXIT;   { Detached }

  Failure := FFailure;
  FFailure:= NIL;
  if Assigned(Failure) then
   begin
    TRY
      OnDone(NIL);               { Lets the owner leave its "busy" state }
    EXCEPT
      FreeAndNil(Failure);       { The exception of OnDone goes on instead. Without this line the one of the work leaks }
      raise;
    END;
    raise Failure;
   end;

  Job := FJob;
  FJob:= NIL;
  OnDone(Job);
end;


procedure TJobThread.Detach;
begin
  FOnDone:= NIL;
end;


{ TJobRunner }

destructor TJobRunner.Destroy;
begin
  Cancel;
  inherited Destroy;
end;


function TJobRunner.Start(Job: TObject; CONST Work: TJobWork; CONST OnDone: TJobDone): Boolean;
VAR Done: TJobDone;
begin
  Result:= NOT FBusy AND NOT FStopped;
  if NOT Result then
   begin
    FreeAndNil(Job);
    EXIT;
   end;

  Done:= OnDone;
  FreeAndNil(FThread);           { It has delivered already: FBusy was FALSE }
  FThread:= TJobThread.Create(Job, Work,
    procedure(Finished: TObject)
    begin
      FBusy:= FALSE;             { First, so that Done can call Start. After Done nothing here touches Self: Done may free it }
      Done(Finished);
    end);
  FBusy:= TRUE;                  { Only after Create returned: when it raises, the next Start tries again. The thread cannot deliver before this line: its call waits in the queue of this thread }
end;


procedure TJobRunner.Cancel;
begin
  if FThread <> NIL
  then FThread.Detach;           { Before the wait, which can run the queued call }
  FreeAndNil(FThread);
  FBusy:= FALSE;
end;


procedure TJobRunner.Stop;
begin
  FStopped:= TRUE;
  if FThread = NIL then EXIT;
  FThread.Detach;
  FThread.Terminate;             { Cancelled answers TRUE from now on }
end;


function TJobRunner.WasStarted: Boolean;
begin
  Result:= FThread <> NIL;
end;


{ TJobRunners }

constructor TJobRunners.Create;
begin
  inherited Create;
  FList:= TObjectList<TJobRunner>.Create;
end;


destructor TJobRunners.Destroy;
begin
  if FList <> NIL
  then StopAll;
  FreeAndNil(FList);
  inherited Destroy;
end;


function TJobRunners.Add: TJobRunner;
begin
  Result:= TJobRunner.Create;
  FList.Add(Result);
end;


procedure TJobRunners.StopAll;
VAR Runner: TJobRunner;
begin
  for Runner in FList do
    Runner.Stop;
end;


end.
