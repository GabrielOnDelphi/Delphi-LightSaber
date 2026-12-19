unit Test.LightVcl.Visual.StatusBarSlide;

{=============================================================================================================
   Unit tests for LightVcl.Visual.StatusBarSlide.pas
   Only what needs no window: the calls from another thread, and the settings.
   Which notice is shown when: Test.LightCore.NoticeQueue.pas. The painting: Demo\VCL\Demo All Visual Controls\
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Classes, System.Rtti,
  LightCore.NoticeQueue,
  LightVcl.Visual.StatusBarSlide;

type
  [TestFixture]
  TTestStatusBarSlide = class
  private
    FBar: TStatusBarSlide;
    FErrors: Integer;
    procedure CallFromThread(CONST Text: string);
    procedure RunQueuedCalls;
    function  PrivateField(CONST FieldName: string): TObject;
    procedure CountError(Sender: TObject);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure CallFromThread_RunsInTheMainThread;
    [Test]
    procedure CallFromThread_AfterTheBarWasFreed_IsDropped;
    [Test]
    procedure HideProgress_RemovesThePin;
    [Test]
    procedure Numbers_ReachTheQueue;
  end;


implementation


procedure TTestStatusBarSlide.Setup;
begin
  FBar:= TStatusBarSlide.Create(NIL);
  FErrors:= 0;
end;


procedure TTestStatusBarSlide.TearDown;
begin
  FreeAndNil(FBar);
end;


{ Returns when the thread has made its call. Not TThread.WaitFor: in the main thread it runs the queued calls }
procedure TTestStatusBarSlide.CallFromThread(CONST Text: string);
VAR Thread: TThread;
begin
  Thread:= TThread.CreateAnonymousThread(
    procedure
    begin
      FBar.SimpleText:= Text;
      FBar.ShowNotice(Text);
      FBar.ShowProgress(Text);
      FBar.PinProgressBar;
    end);
  try
    Thread.FreeOnTerminate:= FALSE;
    Thread.Start;
    while NOT Thread.Finished do
      Sleep(1);
    Assert.IsNull(Thread.FatalException, 'The thread raised');
  finally
    FreeAndNil(Thread);
  end;
end;


procedure TTestStatusBarSlide.CountError(Sender: TObject);
begin
  Inc(FErrors);
end;


{ CheckSynchronize raises no exception of a queued call: it hands it to ApplicationHandleException, and that shows a
  message box, which would stop the test run. Here the exception is counted. }
procedure TTestStatusBarSlide.RunQueuedCalls;
VAR OldHandler: procedure(Sender: TObject) of object;
begin
  OldHandler:= ApplicationHandleException;
  ApplicationHandleException:= CountError;
  try
    CheckSynchronize;
  finally
    ApplicationHandleException:= OldHandler;
  end;
end;


{ The queue and the progress area of the bar are private: read them through RTTI }
function TTestStatusBarSlide.PrivateField(CONST FieldName: string): TObject;
VAR Context: TRttiContext;
begin
  Result:= Context.GetType(TStatusBarSlide).GetField(FieldName).GetValue(FBar).AsObject;
end;


procedure TTestStatusBarSlide.CallFromThread_RunsInTheMainThread;
VAR
  Queue: TNoticeQueue;
  Progress: TNoticeProgress;
begin
  Queue   := PrivateField('FQueue') as TNoticeQueue;
  Progress:= PrivateField('FProgress') as TNoticeProgress;

  CallFromThread('hello');
  Assert.AreEqual('', FBar.SimpleText, 'The thread wrote SimpleText itself');
  Assert.AreEqual(0, Queue.Count,      'The thread wrote the notice itself');
  Assert.IsFalse(Progress.Visible,     'The thread wrote the progress line itself');

  RunQueuedCalls;
  Assert.AreEqual(0, FErrors, 'A queued call raised');
  Assert.AreEqual('hello', FBar.SimpleText);
  Assert.AreEqual(1, Queue.Count);
  Assert.AreEqual('hello', Queue[0].Text);
  Assert.IsTrue(Queue[0].Kind = nkInfo, 'A call without a kind is an info');
  Assert.AreEqual('hello', Progress.Text);
  Assert.IsTrue(Progress.Pinned);
end;


procedure TTestStatusBarSlide.HideProgress_RemovesThePin;
VAR Progress: TNoticeProgress;
begin
  Progress:= PrivateField('FProgress') as TNoticeProgress;
  FBar.PinProgressBar;
  Assert.IsTrue(Progress.Visible);
  FBar.HideProgress;
  Assert.IsFalse(Progress.Visible);
  Assert.IsFalse(Progress.Pinned);
end;


procedure TTestStatusBarSlide.Numbers_ReachTheQueue;
VAR Queue: TNoticeQueue;
begin
  Queue:= PrivateField('FQueue') as TNoticeQueue;
  FBar.ShowTime        := 11000;  Assert.AreEqual(11000, Queue.ShowTime);
  FBar.MinShowTime     :=  4000;  Assert.AreEqual( 4000, Queue.MinShowTime);
  FBar.MaxLag          := 31000;  Assert.AreEqual(31000, Queue.MaxLag);
  FBar.ReadTurns       :=     5;  Assert.AreEqual(    5, Queue.ReadTurns);
  FBar.LastTurns       :=     6;  Assert.AreEqual(    6, Queue.LastTurns);
  FBar.ProgressHideTime:= 61000;  Assert.AreEqual(61000, (PrivateField('FProgress') as TNoticeProgress).HideTime);
  FBar.ProgressWidth   :=    30;
  FBar.PanelWidth      :=    50;
  FBar.SlideTime       :=   300;

  Assert.AreEqual(11000, FBar.ShowTime);
  Assert.AreEqual( 4000, FBar.MinShowTime);
  Assert.AreEqual(31000, FBar.MaxLag);
  Assert.AreEqual(    5, FBar.ReadTurns);
  Assert.AreEqual(    6, FBar.LastTurns);
  Assert.AreEqual(61000, FBar.ProgressHideTime);
  Assert.AreEqual(   30, FBar.ProgressWidth);
  Assert.AreEqual(   50, FBar.PanelWidth);
  Assert.AreEqual(  300, FBar.SlideTime);
end;


{ Without the link, the queued calls reach the freed bar: FastMM has overwritten its fields, so they raise an access violation }
procedure TTestStatusBarSlide.CallFromThread_AfterTheBarWasFreed_IsDropped;
begin
  CallFromThread('late');
  FreeAndNil(FBar);
  RunQueuedCalls;
  Assert.AreEqual(0, FErrors, 'A late call reached the freed bar');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestStatusBarSlide);

end.
