unit Test.FormUpdaterNotifier;

{=============================================================================================================
   Unit tests for FrameVCL\FormUpdaterNotifier.pas

   Covers:
     * Who owns the five events of the global Updater while one or two windows are open, and after they close.
       A window that closes must never leave a handler of itself in the Updater: the next check would call a freed form.
     * The news appears exactly once in the log after a click on "Check for news".
     * The text of the red bar after a failed check, and the color of "No news today." on a skin.

   No test opens the Internet: the news file comes from TNewsServer, on 127.0.0.1.
   No test shows a window: with news, or after an error, a hidden TFrmUpdater calls ShowModal, so the tests use TUpdaterProbe.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, System.Types, System.Net.Socket,
  DUnitX.TestFramework,
  FormUpdaterNotifier;

TYPE
  { The real window, but ShowModal only counts }
  TUpdaterProbe = class(TFrmUpdater)
  public
    ModalCount: Integer;
    function ShowModal: Integer; override;
  end;

  { An HTTP server on 127.0.0.1, on a free port, that answers every request with the same news file.
    The small twin of TLocalHttpServer in Test.LightCore.Download.pas: linking that unit would add its tests to this EXE. }
  TNewsServer = class
  strict private
    FListener: TSocket;
    FThread: TThread;
    FResponse: TBytes;
    procedure Serve;
    procedure AnswerClient(Client: TSocket);
  public
    constructor Create(CONST Body: string);
    destructor Destroy; override;
    function Url: string;
  end;

  [TestFixture]
  TTestFormUpdaterNotifier = class
  private
    FFormA: TUpdaterProbe;
    FFormB: TUpdaterProbe;
    FServer: TNewsServer;
    FHostNewsCalls: Integer;
    procedure openForm(OUT Form: TUpdaterProbe);
    procedure setHostHandlers;
    procedure checkOwner(Expected: TObject; CONST Moment: string);
    procedure checkHostHandlers(CONST Moment: string; ExpectedNews: TNotifyEvent);
    procedure startServer;
    function  headlineCount(Form: TUpdaterProbe): Integer;
    procedure clickCheckForNews(Form: TUpdaterProbe);

    { The handlers of the "host program" }
    procedure HostStart    (Sender: TObject);
    procedure HostNews     (Sender: TObject);
    procedure HostNoNews   (Sender: TObject);
    procedure HostEnd      (Sender: TObject);
    procedure HostError    (Sender: TObject; Msg: string);
    procedure HostNewsLater(Sender: TObject);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Who owns the events of the Updater }
    [Test]
    procedure Test_OneWindow_GivesTheHandlersBack;

    [Test]
    procedure Test_FirstWindowClosedFirst_SecondKeepsTheEvents;

    [Test]
    procedure Test_FirstWindowClosedFirst_BothClosed_HostOwnsTheEvents;

    [Test]
    procedure Test_SecondWindowClosedFirst_HostOwnsTheEvents;

    [Test]
    procedure Test_HostReplacesOneHandler_OneWindow;

    [Test]
    procedure Test_HostReplacesOneHandler_FirstWindowClosedFirst;

    [Test]
    procedure Test_HostReplacesOneHandler_SecondWindowClosedFirst;

    { Check for news }
    [Test]
    procedure Test_ManualCheck_News_ShownOnce;

    [Test]
    procedure Test_ManualCheck_News_EventOfTheHost_ShownOnce;

    [Test]
    procedure Test_ManualCheck_News_SecondWindowOpen_ShownOnce;

    [Test]
    procedure Test_ManualCheck_NoNews_ShownOnce;

    [Test]
    procedure Test_ManualCheck_KeepsTheDelayOfTheHost;

    { Labels }
    [Test]
    procedure Test_FailedCheckBeforeOpening_RedBarHasText;

    [Test]
    procedure Test_NoNews_TextTakesTheColorOfTheSkin;
  end;


IMPLEMENTATION

USES
  System.UITypes, Vcl.Controls,
  LightVcl.Visual.AppData,
  ciUpdater;

CONST
  TestHeadline = 'Headline of the test news';

  { NewsID = 0: never higher than the last ID that the Updater saw, so there is news only with ForceNewsFound }
  NewsFile = '[Header]'                + #13#10
           + 'Signature=LightUpdater'  + #13#10
           + 'Version=4'               + #13#10
           + '[News]'                  + #13#10
           + 'AppVersion=0.0.0.1'      + #13#10
           + 'NewsID=0'                + #13#10
           + 'NewsHeadline='+ TestHeadline + #13#10
           + 'NewsBody=First line|Second line' + #13#10;


{-------------------------------------------------------------------------------------------------------------
   TUpdaterProbe
-------------------------------------------------------------------------------------------------------------}
function TUpdaterProbe.ShowModal: Integer;
begin
  Inc(ModalCount);
  Result:= mrCancel;
end;



{-------------------------------------------------------------------------------------------------------------
   TNewsServer
-------------------------------------------------------------------------------------------------------------}
constructor TNewsServer.Create(CONST Body: string);
VAR
  Head: string;
  BodyBytes: TBytes;
begin
  inherited Create;
  BodyBytes:= TEncoding.ASCII.GetBytes(Body);
  Head:= 'HTTP/1.1 200 OK'          + #13#10
       + 'Content-Type: text/plain' + #13#10
       + 'Content-Length: ' + IntToStr(Length(BodyBytes)) + #13#10
       + 'Connection: close'        + #13#10
       + #13#10;
  FResponse:= TEncoding.ASCII.GetBytes(Head) + BodyBytes;

  FListener:= TSocket.Create(TSocketType.TCP);
  FListener.Listen('127.0.0.1', '', 0);   { Port 0 = the OS picks a free port }

  FThread:= TThread.CreateAnonymousThread(Serve);
  FThread.FreeOnTerminate:= FALSE;
  FThread.Start;
end;


destructor TNewsServer.Destroy;
begin
  if FThread <> NIL then
    begin
      FThread.Terminate;
      FThread.WaitFor;
      FreeAndNil(FThread);
    end;

  { ForceClosed: a listening TSocket counts as Connected, and shutdown() on it raises WSAENOTCONN }
  if FListener <> NIL then
    begin
      FListener.Close(TRUE);
      FreeAndNil(FListener);
    end;
  inherited;
end;


function TNewsServer.Url: string;
begin
  Result:= 'http://127.0.0.1:' + IntToStr(FListener.LocalPort) + '/OnlineNews.ini';
end;


{ Runs in the server thread }
procedure TNewsServer.Serve;
VAR Client: TSocket;
begin
  while NOT TThread.CheckTerminated do
    begin
      Client:= FListener.Accept(50);   { NIL after 50 ms without a connection }
      if Client <> NIL then
        TRY
          AnswerClient(Client);
        FINALLY
          FreeAndNil(Client);
        END;
    end;
end;


{ Reads the request head (up to the empty line), sends the response, closes the connection }
procedure TNewsServer.AnswerClient(Client: TSocket);
VAR
  Buffer: TBytes;
  Count: Integer;
  Head: string;
begin
  SetLength(Buffer, 4096);
  Head:= '';
  repeat
    if TSocket.Select(TFDSet.Create(Client), NIL, NIL, 5000 * 1000) <> TWaitResult.wrSignaled   { Microseconds }
    then raise ESocketError.Create('TNewsServer: no request within 5 s');
    Count:= Client.Receive(Buffer[0], Length(Buffer), []);    { The [] picks the untyped-buffer overload. See TLocalHttpServer.AnswerClient }
    if Count > 0
    then Head:= Head + TEncoding.ASCII.GetString(Buffer, 0, Count);
  until (Count <= 0) OR (Pos(#13#10#13#10, Head) > 0);

  Client.Send(FResponse);
  Client.Close(TRUE);
end;



{-------------------------------------------------------------------------------------------------------------
   FIXTURE
-------------------------------------------------------------------------------------------------------------}
procedure TTestFormUpdaterNotifier.Setup;
begin
  FHostNewsCalls:= 0;
  FreeAndNil(Updater);                 { Defensive: TUpdater.Create asserts that the global is NIL }
  Updater:= TUpdater.Create('');       { Empty URL: the timer is created disabled, so nothing goes to the network }
  Updater.ForceNewsFound:= FALSE;
end;


procedure TTestFormUpdaterNotifier.TearDown;
begin
  FreeAndNil(FFormB);
  FreeAndNil(FFormA);
  if Updater <> NIL
  then Updater.ForceNewsFound:= FALSE;   { The destructor of the Updater saves it to the INI file }
  FreeAndNil(Updater);
  FreeAndNil(FServer);
end;


procedure TTestFormUpdaterNotifier.HostStart(Sender: TObject);
begin
  { Its address is what the tests check }
end;


procedure TTestFormUpdaterNotifier.HostNews(Sender: TObject);
begin
  { Its address is what the tests check }
end;


procedure TTestFormUpdaterNotifier.HostNoNews(Sender: TObject);
begin
  { Its address is what the tests check }
end;


procedure TTestFormUpdaterNotifier.HostEnd(Sender: TObject);
begin
  { Its address is what the tests check }
end;


procedure TTestFormUpdaterNotifier.HostError(Sender: TObject; Msg: string);
begin
  { Its address is what the tests check }
end;


procedure TTestFormUpdaterNotifier.HostNewsLater(Sender: TObject);
begin
  Inc(FHostNewsCalls);
end;


procedure TTestFormUpdaterNotifier.openForm(OUT Form: TUpdaterProbe);
begin
  AppData.CreateFormHidden(TUpdaterProbe, Form);
end;


procedure TTestFormUpdaterNotifier.setHostHandlers;
begin
  Updater.OnUpdateStart := HostStart;
  Updater.OnHasNews     := HostNews;
  Updater.OnNoNews      := HostNoNews;
  Updater.OnConnectError:= HostError;
  Updater.OnUpdateEnd   := HostEnd;
end;


{ Compares addresses only. It never calls a handler, so a handler that points into a freed form cannot crash the run. }
procedure TTestFormUpdaterNotifier.checkOwner(Expected: TObject; CONST Moment: string);
VAR Events: RUpdaterEvents;
begin
  Events.ReadFrom(Updater);
  Assert.IsTrue(TMethod(Events.OnUpdateStart ).Data = Pointer(Expected), Moment + ': wrong owner of OnUpdateStart');
  Assert.IsTrue(TMethod(Events.OnHasNews     ).Data = Pointer(Expected), Moment + ': wrong owner of OnHasNews');
  Assert.IsTrue(TMethod(Events.OnNoNews      ).Data = Pointer(Expected), Moment + ': wrong owner of OnNoNews');
  Assert.IsTrue(TMethod(Events.OnConnectError).Data = Pointer(Expected), Moment + ': wrong owner of OnConnectError');
  Assert.IsTrue(TMethod(Events.OnUpdateEnd   ).Data = Pointer(Expected), Moment + ': wrong owner of OnUpdateEnd');
end;


{ All windows are closed. Each event must hold its own handler of the host again, not the one of another event }
procedure TTestFormUpdaterNotifier.checkHostHandlers(CONST Moment: string; ExpectedNews: TNotifyEvent);
VAR Events: RUpdaterEvents;
begin
  checkOwner(Self, Moment);

  Events.ReadFrom(Updater);
  Assert.IsTrue(TMethod(Events.OnUpdateStart ).Code = @TTestFormUpdaterNotifier.HostStart,  Moment + ': wrong handler in OnUpdateStart');
  Assert.IsTrue(TMethod(Events.OnHasNews     ).Code = TMethod(ExpectedNews).Code,           Moment + ': wrong handler in OnHasNews');
  Assert.IsTrue(TMethod(Events.OnNoNews      ).Code = @TTestFormUpdaterNotifier.HostNoNews, Moment + ': wrong handler in OnNoNews');
  Assert.IsTrue(TMethod(Events.OnConnectError).Code = @TTestFormUpdaterNotifier.HostError,  Moment + ': wrong handler in OnConnectError');
  Assert.IsTrue(TMethod(Events.OnUpdateEnd   ).Code = @TTestFormUpdaterNotifier.HostEnd,    Moment + ': wrong handler in OnUpdateEnd');
end;


procedure TTestFormUpdaterNotifier.startServer;
begin
  FServer:= TNewsServer.Create(NewsFile);
  FreeAndNil(Updater);
  Updater:= TUpdater.Create(FServer.Url);
end;


function TTestFormUpdaterNotifier.headlineCount(Form: TUpdaterProbe): Integer;
VAR
  LogText: string;
  Found: Integer;
begin
  Result:= 0;
  LogText:= Form.Log.RamLog.GetAsText;
  Found:= Pos(TestHeadline, LogText);
  while Found > 0 do
    begin
      Inc(Result);
      Found:= Pos(TestHeadline, LogText, Found + Length(TestHeadline));
    end;
end;


procedure TTestFormUpdaterNotifier.clickCheckForNews(Form: TUpdaterProbe);
begin
  Form.btnCheckManuallyClick(NIL);
  Assert.IsFalse(Updater.ConnectionError, 'Precondition: the test server on 127.0.0.1 gave no news file. A firewall that blocks this EXE? Message: ' + Form.lblConnectError.Caption);
end;



{-------------------------------------------------------------------------------------------------------------
   WHO OWNS THE EVENTS OF THE UPDATER
-------------------------------------------------------------------------------------------------------------}
procedure TTestFormUpdaterNotifier.Test_OneWindow_GivesTheHandlersBack;
begin
  setHostHandlers;
  openForm(FFormA);
  checkOwner(FFormA, 'Window open');

  FreeAndNil(FFormA);
  checkHostHandlers('Window closed', HostNews);
end;


{ Without a hand-over the second window is deaf: a failed check shows neither an error text nor a status }
procedure TTestFormUpdaterNotifier.Test_FirstWindowClosedFirst_SecondKeepsTheEvents;
begin
  setHostHandlers;
  openForm(FFormA);
  openForm(FFormB);
  checkOwner(FFormB, 'Both windows open');

  FreeAndNil(FFormA);
  checkOwner(FFormB, 'First window closed, second still open');
end;


{ Without a hand-over the Updater ends with the handlers of the first window, which is freed: the next check crashes }
procedure TTestFormUpdaterNotifier.Test_FirstWindowClosedFirst_BothClosed_HostOwnsTheEvents;
begin
  setHostHandlers;
  openForm(FFormA);
  openForm(FFormB);

  FreeAndNil(FFormA);
  FreeAndNil(FFormB);
  checkHostHandlers('Both windows closed', HostNews);
end;


procedure TTestFormUpdaterNotifier.Test_SecondWindowClosedFirst_HostOwnsTheEvents;
begin
  setHostHandlers;
  openForm(FFormA);
  openForm(FFormB);

  FreeAndNil(FFormB);
  checkOwner(FFormA, 'Second window closed, first still open');

  FreeAndNil(FFormA);
  checkHostHandlers('Both windows closed', HostNews);
end;


procedure TTestFormUpdaterNotifier.Test_HostReplacesOneHandler_OneWindow;
begin
  setHostHandlers;
  openForm(FFormA);
  Updater.OnHasNews:= HostNewsLater;

  FreeAndNil(FFormA);
  checkHostHandlers('Window closed', HostNewsLater);
end;


procedure TTestFormUpdaterNotifier.Test_HostReplacesOneHandler_FirstWindowClosedFirst;
begin
  setHostHandlers;
  openForm(FFormA);
  Updater.OnHasNews:= HostNewsLater;
  openForm(FFormB);

  FreeAndNil(FFormA);
  FreeAndNil(FFormB);
  checkHostHandlers('Both windows closed', HostNewsLater);
end;


procedure TTestFormUpdaterNotifier.Test_HostReplacesOneHandler_SecondWindowClosedFirst;
begin
  setHostHandlers;
  openForm(FFormA);
  openForm(FFormB);
  Updater.OnHasNews:= HostNewsLater;

  FreeAndNil(FFormB);
  FreeAndNil(FFormA);
  checkHostHandlers('Both windows closed', HostNewsLater);
end;



{-------------------------------------------------------------------------------------------------------------
   CHECK FOR NEWS
-------------------------------------------------------------------------------------------------------------}

{ GetNews runs OnHasNews, which shows the news. The click must not show them a second time. }
procedure TTestFormUpdaterNotifier.Test_ManualCheck_News_ShownOnce;
begin
  startServer;
  Updater.ForceNewsFound:= TRUE;
  openForm(FFormA);

  clickCheckForNews(FFormA);
  Assert.IsTrue(Updater.HasNews, 'Precondition: there must be news');
  Assert.AreEqual(1, FFormA.ModalCount, 'Precondition: OnHasNews of the window must have run');
  Assert.AreEqual(1, headlineCount(FFormA), 'The headline must be in the log exactly once');

  { HasNews is TRUE now, from the check above }
  clickCheckForNews(FFormA);
  Assert.AreEqual(1, headlineCount(FFormA), 'A second check empties the log and shows the headline once again');
end;


{ The host took OnHasNews over while the window was open, so nothing but the click can show the news here }
procedure TTestFormUpdaterNotifier.Test_ManualCheck_News_EventOfTheHost_ShownOnce;
begin
  startServer;
  Updater.ForceNewsFound:= TRUE;
  openForm(FFormA);
  Updater.OnHasNews:= HostNewsLater;

  clickCheckForNews(FFormA);
  Assert.AreEqual(1, FHostNewsCalls, 'Precondition: the handler of the host must have run');
  Assert.AreEqual(1, headlineCount(FFormA), 'The window where the user clicked must show the news');
end;


{ DNA Baser opens a new window at every click on its menu item. The events belong to the second window; the user clicks in the first one. }
procedure TTestFormUpdaterNotifier.Test_ManualCheck_News_SecondWindowOpen_ShownOnce;
begin
  startServer;
  Updater.ForceNewsFound:= TRUE;
  openForm(FFormA);
  openForm(FFormB);

  clickCheckForNews(FFormA);
  Assert.AreEqual(1, FFormB.ModalCount, 'Precondition: OnHasNews of the second window must have run');
  Assert.AreEqual(1, headlineCount(FFormA), 'The window where the user clicked must show the news');
end;


{ Without news no event shows the text of the news file, so the click does it }
procedure TTestFormUpdaterNotifier.Test_ManualCheck_NoNews_ShownOnce;
begin
  startServer;
  Updater.ForceNewsFound:= FALSE;
  openForm(FFormA);

  clickCheckForNews(FFormA);
  Assert.IsFalse(Updater.HasNews, 'Precondition: there must be no news');
  Assert.AreEqual(1, headlineCount(FFormA), 'The headline must be in the log exactly once');
end;


{ Delay is the setting of the host program for its own later checks. GetNews does not read it. }
procedure TTestFormUpdaterNotifier.Test_ManualCheck_KeepsTheDelayOfTheHost;
begin
  startServer;
  Updater.Delay:= 40;
  openForm(FFormA);

  clickCheckForNews(FFormA);
  Assert.AreEqual(40, Updater.Delay, 'A manual check must not change the delay of the automatic checks');
end;



{-------------------------------------------------------------------------------------------------------------
   LABELS
-------------------------------------------------------------------------------------------------------------}

{ The Updater keeps only the fact that the last check failed, not the text }
procedure TTestFormUpdaterNotifier.Test_FailedCheckBeforeOpening_RedBarHasText;
begin
  Updater.ConnectionError:= TRUE;
  openForm(FFormA);

  Assert.IsTrue(FFormA.lblConnectError.Visible, 'Precondition: the red bar is shown after a failed check');
  Assert.IsTrue(Trim(FFormA.lblConnectError.Caption) <> '', 'The red bar must say something');
end;


{ "No news today." has no background of its own. Without seFont the VCL draws it in Font.Color, which is dark: unreadable on a dark skin. }
procedure TTestFormUpdaterNotifier.Test_NoNews_TextTakesTheColorOfTheSkin;
begin
  openForm(FFormA);

  FFormA.OnUpdateStart(NIL);
  Assert.IsFalse(FFormA.lblStatus.Transparent, 'Precondition: "Checking for news..." has its own background');
  Assert.IsFalse(seFont in FFormA.lblStatus.StyleElements, 'On its own background the label keeps its own text color');

  FFormA.OnNoNews(NIL);
  Assert.IsTrue(FFormA.lblStatus.Transparent, 'Precondition: "No news today." is drawn on the background of the window');
  Assert.IsTrue(seFont in FFormA.lblStatus.StyleElements, 'On the background of the window the skin must choose the text color');

  FFormA.OnUpdateStart(NIL);
  Assert.IsFalse(seFont in FFormA.lblStatus.StyleElements, 'The next check must take its own colors back');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestFormUpdaterNotifier);

end.
