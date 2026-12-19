unit Test.LightCore.NoticeQueue;

{=============================================================================================================
   Unit tests for LightCore.NoticeQueue.pas
   No timer and no Sleep: the clock is a number the test passes in.

   The expected times come from the rules that the status bar was designed with, not from the code:
     a turn lasts 10 s (3 s at least), the queue never runs more than 30 s behind,
     a read notice stays 2 turns, the last notice stays open 3 turns.
   Three notices at once: msg1 open 0-10 s, msg2 10-20 s, msg3 20-50 s; msg1 gone at 30 s, msg2 at 40 s.

   How a test writes the content of the queue, left to right: 'r:msg1 o:msg2 w:msg3'
     r = read (narrow), o = open, w = waiting (narrow).
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  LightCore.NoticeQueue;

type
  [TestFixture]
  TTestNoticeQueue = class
  private
    FQueue: TNoticeQueue;
    FNow: Int64;
    procedure AddMany(HowMany: Integer);
    procedure PlayTo(Ms: Int64);
    function  Content: string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    { Turns }
    [Test]
    procedure ThreeAtOnce_FollowTheTimeline;
    [Test]
    procedure LoneNotice_StaysThreeTurns;
    [Test]
    procedure NewerNotice_WaitsUntilTheTurnEnds;
    [Test]
    procedure NewerNotice_AfterAFullTurn_OpensAtOnce;
    [Test]
    procedure ReadTurns0_ReadNoticeLeavesAtOnce;

    { Speed }
    [Test]
    [TestCase('1 waiting',  '1,10000')]
    [TestCase('3 waiting',  '3,10000')]
    [TestCase('5 waiting',  '5,6000')]
    [TestCase('10 waiting', '10,3000')]
    procedure TurnLength(Waiting, ExpectedMs: Integer);
    [Test]
    procedure TenWaiting_LastOneOpensAt30s;
    [Test]
    procedure FiveWaiting_OpenEvery6s;
    [Test]
    procedure ShorterTurn_KeepsThePartAlreadyUsed;
    [Test]
    procedure TwentyAtOnce_OldestWaitingAreSkipped;
    [Test]
    procedure EveryNoticeHasItsOwnDeadline;

    { The same text again }
    [Test]
    procedure SameText_OpenAlone_RestartsTheTurn;
    [Test]
    procedure SameText_OpenWhileOthersWait_OnlyCounts;
    [Test]
    procedure SameText_Waiting_OnlyCounts;
    [Test]
    procedure SameText_Waiting_KeepsItsDeadline;
    [Test]
    procedure SameText_Read_MovesToTheEndAsUnread;
    [Test]
    procedure SameText_Read_GetsANewDeadline;
    [Test]
    procedure SameText_KeepsTheMoreSevereKind;
    [Test]
    procedure EmptyText_IsIgnored;

    { Click }
    [Test]
    procedure Click_OnReadNotice_OpensItForAFullTurn;
    [Test]
    procedure Click_OnWaitingNotice_KeepsTheOrder;
    [Test]
    procedure Click_OnOpenOrUnknownNotice_ChangesNothing;
    [Test]
    procedure Click_WhilePaused_OpensAndWaitsForTheResume;

    { A notice that is not on the screen yet }
    [Test]
    procedure NotPainted_DoesNotAge;
    [Test]
    procedure BlockedProgram_OpensOneNoticeAndWaitsForThePaint;
    [Test]
    procedure BlockedProgram_CatchesUpWithShortTurns;

    { Mouse over the bar }
    [Test]
    procedure Paused_StopsTheClock;
    [Test]
    procedure Paused_TurnIsOver_NewNoticeWaitsForTheResume;
    [Test]
    procedure Paused_EmptyQueue_OpensTheFirstNotice;

    { Timer }
    [Test]
    procedure NextEvent_TellsTheTimeToTheNextChange;
    [Test]
    procedure NextEvent_NoneWhenNothingCanChange;

    { Settings }
    [Test]
    procedure LastTurns_IsUsed;
    [Test]
    procedure MinShowTime_IsUsed;
    [Test]
    procedure MaxLag_IsUsed;
    [Test]
    procedure BadNumbers_Raise;
    [Test]
    procedure ShowTimeBelowMinShowTime_ShowTimeWins;
  end;


  [TestFixture]
  TTestNoticeProgress = class
  private
    FProgress: TNoticeProgress;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure HidesItself60sAfterTheLastLine;
    [Test]
    procedure NewLine_ReplacesTheOldOne;
    [Test]
    procedure Pinned_StaysUntilHide;
    [Test]
    procedure PinBeforeTheFirstLine_ShowsAnEmptyArea;
    [Test]
    procedure Hide_RemovesThePin;
    [Test]
    procedure NextEvent_IsTheTimeToHide;
    [Test]
    procedure LineAfterThePin_KeepsThePin;
    [Test]
    procedure HideTime_IsUsed;
    [Test]
    procedure BadHideTime_Raises;
  end;


implementation

CONST
  Tick = 50;    { Every time used by these tests is a multiple of it }


{-------------------------------------------------------------------------------------------------------------
   Tools
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.Setup;
begin
  FQueue:= TNoticeQueue.Create;
  FNow:= 0;
end;


procedure TTestNoticeQueue.TearDown;
begin
  FreeAndNil(FQueue);
end;


{ Adds msg1, msg2, ... at the same moment }
procedure TTestNoticeQueue.AddMany(HowMany: Integer);
VAR i: Integer;
begin
  for i:= 1 to HowMany do
    FQueue.Add('msg'+ IntToStr(i), nkInfo, FNow);
end;


{ Lets the time run to Ms, as a bar that paints every change at once }
procedure TTestNoticeQueue.PlayTo(Ms: Int64);
begin
  FQueue.Update(FNow);
  FQueue.MarkShown(FNow);
  while FNow < Ms do
    begin
      Inc(FNow, Tick);
      FQueue.Update(FNow);
      FQueue.MarkShown(FNow);
    end;
end;


function TTestNoticeQueue.Content: string;
CONST Letters: array[TNoticeState] of string = ('w:', 'o:', 'r:');
VAR i: Integer;
begin
  Result:= '';
  for i:= 0 to FQueue.Count- 1 do
    Result:= Result+ ' '+ Letters[FQueue[i].State]+ FQueue[i].Text;
  Result:= Trim(Result);
end;



{-------------------------------------------------------------------------------------------------------------
   Turns
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.ThreeAtOnce_FollowTheTimeline;
begin
  AddMany(3);
  PlayTo( 9950);  Assert.AreEqual('o:msg1 w:msg2 w:msg3', Content);
  PlayTo(10000);  Assert.AreEqual('r:msg1 o:msg2 w:msg3', Content);
  PlayTo(19950);  Assert.AreEqual('r:msg1 o:msg2 w:msg3', Content);
  PlayTo(20000);  Assert.AreEqual('r:msg1 r:msg2 o:msg3', Content);
  PlayTo(29950);  Assert.AreEqual('r:msg1 r:msg2 o:msg3', Content);
  PlayTo(30000);  Assert.AreEqual('r:msg2 o:msg3', Content);
  PlayTo(39950);  Assert.AreEqual('r:msg2 o:msg3', Content);
  PlayTo(40000);  Assert.AreEqual('o:msg3', Content);
  PlayTo(49950);  Assert.AreEqual('o:msg3', Content);
  PlayTo(50000);  Assert.AreEqual('', Content);
end;


procedure TTestNoticeQueue.LoneNotice_StaysThreeTurns;
begin
  AddMany(1);
  PlayTo(29950);  Assert.AreEqual('o:msg1', Content);
  PlayTo(30000);  Assert.AreEqual('', Content);
end;


procedure TTestNoticeQueue.NewerNotice_WaitsUntilTheTurnEnds;
begin
  AddMany(1);
  PlayTo(5000);
  FQueue.Add('late', nkInfo, FNow);
  PlayTo( 9950);  Assert.AreEqual('o:msg1 w:late', Content);
  PlayTo(10000);  Assert.AreEqual('r:msg1 o:late', Content);
end;


procedure TTestNoticeQueue.NewerNotice_AfterAFullTurn_OpensAtOnce;
begin
  AddMany(1);
  PlayTo(25000);
  FQueue.Add('late', nkInfo, FNow);
  Assert.AreEqual('r:msg1 o:late', Content);
end;


procedure TTestNoticeQueue.ReadTurns0_ReadNoticeLeavesAtOnce;
begin
  FQueue.ReadTurns:= 0;
  AddMany(2);
  PlayTo( 9950);  Assert.AreEqual('o:msg1 w:msg2', Content);
  PlayTo(10000);  Assert.AreEqual('o:msg2', Content);
end;



{-------------------------------------------------------------------------------------------------------------
   Speed
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.TurnLength(Waiting, ExpectedMs: Integer);
begin
  AddMany(Waiting+ 1);                { The first one opens at once }
  Assert.AreEqual(Double(ExpectedMs), FQueue.TurnMs, 0.001);
end;


procedure TTestNoticeQueue.TenWaiting_LastOneOpensAt30s;
begin
  AddMany(11);
  PlayTo(29950);
  Assert.AreEqual('msg11', FQueue[FQueue.Count- 1].Text);
  Assert.IsTrue(FQueue[FQueue.Count- 1].State = nsWaiting, 'msg11 opened before 30 s: '+ Content);
  PlayTo(30000);
  Assert.IsTrue(FQueue[FQueue.Count- 1].State = nsOpen, 'msg11 is not open at 30 s: '+ Content);
end;


procedure TTestNoticeQueue.FiveWaiting_OpenEvery6s;
begin
  AddMany(6);
  PlayTo( 5950);  Assert.AreEqual('o:msg1 w:msg2 w:msg3 w:msg4 w:msg5 w:msg6', Content);
  PlayTo( 6000);  Assert.AreEqual('r:msg1 o:msg2 w:msg3 w:msg4 w:msg5 w:msg6', Content);
  PlayTo(12000);  Assert.AreEqual('r:msg1 r:msg2 o:msg3 w:msg4 w:msg5 w:msg6', Content);
  PlayTo(18000);  Assert.AreEqual('r:msg2 r:msg3 o:msg4 w:msg5 w:msg6', Content);   { msg1: 2 turns of 6 s as a read notice }
end;


{ Half of the turn of msg1 is used when 10 more notices come at 5 s.
  The last of them must open 30 s later, and 9.5 turns are left until then: one turn = 30 / 9.5 = 3.158 s.
  So msg1 narrows after another half of a turn, 1.579 s later, at 6.579 s. }
procedure TTestNoticeQueue.ShorterTurn_KeepsThePartAlreadyUsed;
VAR i: Integer;
begin
  AddMany(1);
  PlayTo(5000);
  for i:= 1 to 10 do
    FQueue.Add('late'+ IntToStr(i), nkInfo, FNow);

  Assert.AreEqual(30000/ 9.5, FQueue.TurnMs, 0.001);
  PlayTo(6550);  Assert.IsTrue(FQueue[0].State = nsOpen, Content);
  PlayTo(6600);  Assert.IsTrue(FQueue[0].State = nsRead, Content);
end;


procedure TTestNoticeQueue.TwentyAtOnce_OldestWaitingAreSkipped;
begin
  AddMany(20);
  Assert.AreEqual('o:msg1 w:msg11 w:msg12 w:msg13 w:msg14 w:msg15 w:msg16 w:msg17 w:msg18 w:msg19 w:msg20', Content);
end;


{ At 11 s, msg2 has used 5/6 of its turn and 4 notices wait until 30 s: 19 s for 3.17 turns = 6 s.
  The late one waits until 41 s: 30 s for 4.17 turns = 7.2 s. The earlier deadline decides }
procedure TTestNoticeQueue.EveryNoticeHasItsOwnDeadline;
begin
  AddMany(6);
  PlayTo(11000);
  FQueue.Add('late', nkInfo, FNow);
  Assert.AreEqual(Double(6000), FQueue.TurnMs, 0.001);
end;



{-------------------------------------------------------------------------------------------------------------
   The same text again
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.SameText_OpenAlone_RestartsTheTurn;
begin
  AddMany(1);
  PlayTo(25000);
  FQueue.Add('msg1', nkInfo, FNow);
  Assert.AreEqual(2, FQueue[0].Repeats);
  PlayTo(54950);  Assert.AreEqual('o:msg1', Content);
  PlayTo(55000);  Assert.AreEqual('', Content);
end;


procedure TTestNoticeQueue.SameText_OpenWhileOthersWait_OnlyCounts;
begin
  AddMany(2);
  PlayTo(9000);
  FQueue.Add('msg1', nkInfo, FNow);
  Assert.AreEqual(2, FQueue[0].Repeats);
  PlayTo(10000);
  Assert.AreEqual('r:msg1 o:msg2', Content);
end;


procedure TTestNoticeQueue.SameText_Waiting_OnlyCounts;
begin
  AddMany(3);
  FQueue.Add('msg2', nkInfo, FNow);
  Assert.AreEqual('o:msg1 w:msg2 w:msg3', Content);
  Assert.AreEqual(2, FQueue[1].Repeats);
  Assert.AreEqual(1, FQueue[2].Repeats);
end;


{ 10 wait, so every turn is 3 s. A new deadline for msg11 at 1 s would make the turns longer }
procedure TTestNoticeQueue.SameText_Waiting_KeepsItsDeadline;
VAR OldId: Cardinal;
begin
  AddMany(11);
  OldId:= FQueue[10].Id;
  PlayTo(1000);
  FQueue.Add('msg11', nkInfo, FNow);
  Assert.AreEqual(Double(3000), FQueue.TurnMs, 0.001);
  Assert.AreEqual(OldId, FQueue[10].Id);
end;


procedure TTestNoticeQueue.SameText_Read_MovesToTheEndAsUnread;
VAR OldId: Cardinal;
begin
  AddMany(3);
  OldId:= FQueue[0].Id;
  PlayTo(12000);
  FQueue.Add('msg1', nkInfo, FNow);
  Assert.AreEqual('o:msg2 w:msg3 w:msg1', Content);
  Assert.AreEqual(2, FQueue[2].Repeats);
  Assert.AreNotEqual(OldId, FQueue[2].Id);       { The bar slides it in as a new panel }
end;


{ At 7 s, 4 notices wait until 30 s: 23 s for 3.83 turns = 6 s. msg1 now waits until 37 s, so it does not shorten them.
  With its old deadline, 30 s, it would: 23 s for 4.83 turns = 4.76 s }
procedure TTestNoticeQueue.SameText_Read_GetsANewDeadline;
begin
  AddMany(6);
  PlayTo(7000);
  FQueue.Add('msg1', nkInfo, FNow);
  Assert.AreEqual(Double(6000), FQueue.TurnMs, 0.001);
end;


procedure TTestNoticeQueue.SameText_KeepsTheMoreSevereKind;
begin
  FQueue.Add('a', nkWarning, 0);
  FQueue.Add('a', nkInfo, 0);
  Assert.IsTrue(FQueue[0].Kind = nkWarning, 'An info lowered a warning');
  FQueue.Add('a', nkError, 0);
  Assert.IsTrue(FQueue[0].Kind = nkError, 'An error did not raise a warning');
end;


procedure TTestNoticeQueue.EmptyText_IsIgnored;
begin
  FQueue.Add('', nkError, 0);
  FQueue.Add('  '#13#10, nkError, 0);
  Assert.AreEqual(0, FQueue.Count);
end;



{-------------------------------------------------------------------------------------------------------------
   Click
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.Click_OnReadNotice_OpensItForAFullTurn;
begin
  AddMany(3);
  PlayTo(15000);
  Assert.IsTrue(FQueue.OpenNotice(FQueue[0].Id, FNow));
  PlayTo(24950);  Assert.AreEqual('o:msg1 r:msg2 w:msg3', Content);
  PlayTo(25000);  Assert.AreEqual('r:msg1 r:msg2 o:msg3', Content);
end;


procedure TTestNoticeQueue.Click_OnWaitingNotice_KeepsTheOrder;
begin
  AddMany(4);
  PlayTo(2000);
  Assert.IsTrue(FQueue.OpenNotice(FQueue[2].Id, FNow));
  Assert.AreEqual('r:msg1 w:msg2 o:msg3 w:msg4', Content);
  PlayTo(12000);
  Assert.AreEqual('r:msg1 o:msg2 r:msg3 w:msg4', Content);
end;


procedure TTestNoticeQueue.Click_OnOpenOrUnknownNotice_ChangesNothing;
begin
  AddMany(2);
  PlayTo(9000);
  Assert.IsFalse(FQueue.OpenNotice(FQueue[0].Id, FNow), 'The open notice');
  Assert.IsFalse(FQueue.OpenNotice(9999, FNow), 'A notice that does not exist');
  PlayTo(10000);
  Assert.AreEqual('r:msg1 o:msg2', Content);     { The turn of msg1 did not start again }
end;


{ The normal case: to click, the mouse must be over the bar, and that stops the clock }
procedure TTestNoticeQueue.Click_WhilePaused_OpensAndWaitsForTheResume;
begin
  AddMany(4);
  PlayTo(2000);
  FQueue.SetPaused(TRUE, FNow);
  Assert.IsTrue(FQueue.OpenNotice(FQueue[2].Id, FNow));
  PlayTo(5000);
  Assert.AreEqual('r:msg1 w:msg2 o:msg3 w:msg4', Content);
  FQueue.SetPaused(FALSE, FNow);
  PlayTo(14950);  Assert.AreEqual('r:msg1 w:msg2 o:msg3 w:msg4', Content);
  PlayTo(15000);  Assert.AreEqual('r:msg1 o:msg2 r:msg3 w:msg4', Content);
end;



{-------------------------------------------------------------------------------------------------------------
   A notice that is not on the screen yet
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.NotPainted_DoesNotAge;
begin
  AddMany(1);
  FQueue.Update(100000);
  Assert.AreEqual('o:msg1', Content);

  Assert.IsTrue (FQueue.MarkShown(100000), 'First paint');
  Assert.IsFalse(FQueue.MarkShown(100000), 'Second paint');
  FQueue.Update(129999);  Assert.AreEqual('o:msg1', Content);
  FQueue.Update(130000);  Assert.AreEqual('', Content);
end;


procedure TTestNoticeQueue.BlockedProgram_OpensOneNoticeAndWaitsForThePaint;
begin
  AddMany(3);
  PlayTo(1000);
  FQueue.Update(100000);          { The program was blocked for 99 s }
  Assert.AreEqual('r:msg1 o:msg2 w:msg3', Content);
  FQueue.Update(200000);
  Assert.AreEqual('r:msg1 o:msg2 w:msg3', Content);
end;


{ msg3 is long overdue, so msg2 gets the shortest turn; nobody waits behind msg3, so it gets 3 turns of 10 s }
procedure TTestNoticeQueue.BlockedProgram_CatchesUpWithShortTurns;
begin
  AddMany(3);
  PlayTo(1000);
  FNow:= 100000;
  PlayTo(102950);  Assert.AreEqual('r:msg1 o:msg2 w:msg3', Content);
  PlayTo(103000);  Assert.AreEqual('r:msg1 r:msg2 o:msg3', Content);
  PlayTo(132950);  Assert.AreEqual('o:msg3', Content);
  PlayTo(133000);  Assert.AreEqual('', Content);
end;



{-------------------------------------------------------------------------------------------------------------
   Mouse over the bar
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.Paused_StopsTheClock;
begin
  AddMany(2);
  PlayTo(4000);
  FQueue.SetPaused(TRUE, FNow);
  PlayTo(12000);
  Assert.AreEqual('o:msg1 w:msg2', Content);

  FQueue.SetPaused(FALSE, FNow);
  PlayTo(17950);  Assert.AreEqual('o:msg1 w:msg2', Content);   { 4 s before the pause + 6 s after it }
  PlayTo(18000);  Assert.AreEqual('r:msg1 o:msg2', Content);
end;


{ The open notice has used 1.5 turns while another one waits: nothing is left to divide the time by }
procedure TTestNoticeQueue.Paused_TurnIsOver_NewNoticeWaitsForTheResume;
begin
  AddMany(1);
  PlayTo(15000);
  FQueue.SetPaused(TRUE, FNow);
  FQueue.Add('late', nkInfo, FNow);
  PlayTo(16000);                     Assert.AreEqual('o:msg1 w:late', Content);
  FQueue.SetPaused(FALSE, FNow);     Assert.AreEqual('r:msg1 o:late', Content);
end;


procedure TTestNoticeQueue.Paused_EmptyQueue_OpensTheFirstNotice;
begin
  FQueue.SetPaused(TRUE, 0);
  AddMany(2);
  Assert.AreEqual('o:msg1 w:msg2', Content);
end;



{-------------------------------------------------------------------------------------------------------------
   Timer
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.NextEvent_TellsTheTimeToTheNextChange;
begin
  AddMany(2);
  PlayTo(4000);   Assert.AreEqual( 6000, FQueue.NextEventMs);   { msg1 narrows at 10 s }
  PlayTo(10000);  Assert.AreEqual(20000, FQueue.NextEventMs);   { msg1 goes away at 30 s }
  PlayTo(30000);  Assert.AreEqual(10000, FQueue.NextEventMs);   { msg2 goes away at 40 s }
end;


procedure TTestNoticeQueue.NextEvent_NoneWhenNothingCanChange;
begin
  Assert.AreEqual(-1, FQueue.NextEventMs, 'Empty queue');
  AddMany(1);
  Assert.AreEqual(-1, FQueue.NextEventMs, 'The open notice is not painted');
  FQueue.MarkShown(0);
  Assert.AreEqual(30000, FQueue.NextEventMs);
  FQueue.SetPaused(TRUE, 0);
  Assert.AreEqual(-1, FQueue.NextEventMs, 'Paused');
end;



{-------------------------------------------------------------------------------------------------------------
   Settings
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeQueue.LastTurns_IsUsed;
begin
  FQueue.LastTurns:= 2;
  AddMany(1);
  PlayTo(19950);  Assert.AreEqual('o:msg1', Content);
  PlayTo(20000);  Assert.AreEqual('', Content);
end;


{ 30 s / 5 s = 6 may wait }
procedure TTestNoticeQueue.MinShowTime_IsUsed;
begin
  FQueue.MinShowTime:= 5000;
  AddMany(20);
  Assert.AreEqual(1+ 6, FQueue.Count);
  Assert.AreEqual(Double(5000), FQueue.TurnMs, 0.001);
end;


{ 15 s / 3 s = 5 may wait }
procedure TTestNoticeQueue.MaxLag_IsUsed;
begin
  FQueue.MaxLag:= 15000;
  AddMany(20);
  Assert.AreEqual(1+ 5, FQueue.Count);
  Assert.AreEqual(Double(3000), FQueue.TurnMs, 0.001);
end;


procedure TTestNoticeQueue.BadNumbers_Raise;
begin
  Assert.WillRaise(procedure begin FQueue.ShowTime   :=  0; end, EArgumentOutOfRangeException, 'ShowTime');
  Assert.WillRaise(procedure begin FQueue.MinShowTime:=  0; end, EArgumentOutOfRangeException, 'MinShowTime');
  Assert.WillRaise(procedure begin FQueue.MaxLag     :=  0; end, EArgumentOutOfRangeException, 'MaxLag');
  Assert.WillRaise(procedure begin FQueue.ReadTurns  := -1; end, EArgumentOutOfRangeException, 'ReadTurns');
  Assert.WillRaise(procedure begin FQueue.LastTurns  :=  0; end, EArgumentOutOfRangeException, 'LastTurns');
end;


procedure TTestNoticeQueue.ShowTimeBelowMinShowTime_ShowTimeWins;
begin
  FQueue.ShowTime:= 2000;          { MinShowTime is 3000 }
  AddMany(2);
  PlayTo(1950);  Assert.AreEqual('o:msg1 w:msg2', Content);
  PlayTo(2000);  Assert.AreEqual('r:msg1 o:msg2', Content);
end;




{-------------------------------------------------------------------------------------------------------------
   TTestNoticeProgress
-------------------------------------------------------------------------------------------------------------}
procedure TTestNoticeProgress.Setup;
begin
  FProgress:= TNoticeProgress.Create;
end;


procedure TTestNoticeProgress.TearDown;
begin
  FreeAndNil(FProgress);
end;


procedure TTestNoticeProgress.HidesItself60sAfterTheLastLine;
begin
  Assert.IsFalse(FProgress.Visible, 'Visible before the first line');
  FProgress.Show('Uploading 1%', 1000);
  FProgress.Show('Uploading 2%', 31000);
  FProgress.Update(90999);  Assert.IsTrue (FProgress.Visible, 'Hidden before 60 s');
  FProgress.Update(91000);  Assert.IsFalse(FProgress.Visible, 'Not hidden after 60 s');
end;


procedure TTestNoticeProgress.NewLine_ReplacesTheOldOne;
begin
  FProgress.Show('Uploading 1%', 0);
  FProgress.Show('Uploading 2%', 0);
  Assert.AreEqual('Uploading 2%', FProgress.Text);
end;


procedure TTestNoticeProgress.Pinned_StaysUntilHide;
begin
  FProgress.Show('Uploading 1%', 0);
  FProgress.Pin;
  FProgress.Update(10000000);
  Assert.IsTrue(FProgress.Visible, 'A pinned area hid itself');
  Assert.AreEqual('Uploading 1%', FProgress.Text);
  FProgress.Hide;
  Assert.IsFalse(FProgress.Visible, 'Hide did not hide a pinned area');
end;


procedure TTestNoticeProgress.PinBeforeTheFirstLine_ShowsAnEmptyArea;
begin
  FProgress.Show('Old line', 0);
  FProgress.Hide;
  FProgress.Pin;
  Assert.IsTrue(FProgress.Visible);
  Assert.AreEqual('', FProgress.Text);
end;


procedure TTestNoticeProgress.Hide_RemovesThePin;
begin
  FProgress.Pin;
  FProgress.Hide;
  FProgress.Show('Next job', 0);
  FProgress.Update(60000);
  Assert.IsFalse(FProgress.Visible, 'The pin of the job before is still there');
end;


procedure TTestNoticeProgress.NextEvent_IsTheTimeToHide;
begin
  Assert.AreEqual(-1, FProgress.NextEventMs(0), 'Hidden');
  FProgress.Show('Uploading 1%', 0);
  Assert.AreEqual(45000, FProgress.NextEventMs(15000));
  FProgress.Pin;
  Assert.AreEqual(-1, FProgress.NextEventMs(15000), 'Pinned');
end;


procedure TTestNoticeProgress.LineAfterThePin_KeepsThePin;
begin
  FProgress.Pin;
  FProgress.Show('Uploading 1%', 0);
  FProgress.Update(10000000);
  Assert.IsTrue(FProgress.Visible);
end;


procedure TTestNoticeProgress.HideTime_IsUsed;
begin
  FProgress.HideTime:= 5000;
  FProgress.Show('Uploading 1%', 0);
  FProgress.Update(4999);  Assert.IsTrue (FProgress.Visible, 'Hidden too early');
  FProgress.Update(5000);  Assert.IsFalse(FProgress.Visible, 'Not hidden');
end;


procedure TTestNoticeProgress.BadHideTime_Raises;
begin
  Assert.WillRaise(procedure begin FProgress.HideTime:= 0; end, EArgumentOutOfRangeException, 'HideTime');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestNoticeQueue);
  TDUnitX.RegisterTestFixture(TTestNoticeProgress);

end.
