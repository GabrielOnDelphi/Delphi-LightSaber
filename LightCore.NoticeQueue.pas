UNIT LightCore.NoticeQueue;

{=============================================================================================================
   2026.12.19
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   TNoticeQueue - decides which notice a status bar shows, so that no message is lost when many come quickly.
   TNoticeProgress - decides how long the progress area of that bar stays.
   Nothing here draws, and there is no timer inside: the caller passes the clock in (milliseconds, any origin).
   TStatusBarSlide in FrameVCL\LightVcl.Visual.StatusBarSlide.pas is the control that draws both.

   A notice is waiting (not read yet), then open (its full text is shown), then read.
   One notice is open at a time. The bar shows the other ones as narrow panels.

   Time is counted in turns:
     A turn lasts ShowTime, less when many notices wait, never less than MinShowTime.
     The open notice becomes read after one turn, but only when a newer notice waits.
     With no newer notice it stays open LastTurns turns, then it goes away.
     A read notice goes away after ReadTurns turns.

   The queue does not fall behind:
     The turn is as long as possible while every waiting notice still opens at most MaxLag after it arrived.
     When more than MaxLag / MinShowTime notices wait, the oldest waiting ones are dropped.

   A turn starts when the bar has painted the open notice (MarkShown), so a notice that opened while the
   program was blocked does not go away unseen.

   The same text again makes no second notice: Repeats grows, and the more severe kind is kept.

   Thread safety: none. Only one thread may use an object of these classes.

   Tests: UnitTesting\Test.LightCore.NoticeQueue.pas
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Math, System.Generics.Collections;

TYPE
  TNoticeKind  = (nkInfo, nkWarning, nkError);        { In the order of severity }
  TNoticeState = (nsWaiting, nsOpen, nsRead);

  TNotice = class
  private
    FId     : Cardinal;
    FText   : string;
    FKind   : TNoticeKind;
    FState  : TNoticeState;
    FRepeats: Integer;
    FArrived: Double;                                 { Clock time, ms }
    FAge    : Double;                                 { In turns, since it got its state. Turns and not ms: a change of the turn length keeps the part already used }
    FShown  : Boolean;                                { The bar has painted it since it opened }
  public
    property Id     : Cardinal     read FId;          { A read notice that comes again gets a new Id }
    property Text   : string       read FText;
    property Kind   : TNoticeKind  read FKind;
    property State  : TNoticeState read FState;
    property Repeats: Integer      read FRepeats;     { How many times the text came. 1 = once }
  end;


  TNoticeQueue = class
  private
    FNotices    : TObjectList<TNotice>;               { In the order in which the bar shows them, the oldest first }
    FOpen       : TNotice;                            { NIL when no notice is open }
    FClock      : Double;
    FTurnMs     : Double;
    FPaused     : Boolean;
    FLastId     : Cardinal;
    FShowTime   : Integer;
    FMinShowTime: Integer;
    FMaxLag     : Integer;
    FReadTurns  : Integer;
    FLastTurns  : Integer;
    function  getCount: Integer;
    function  getItem(Index: Integer): TNotice;
    function  newId: Cardinal;
    function  shortestTurn: Integer;
    function  firstWaiting: TNotice;
    function  clockRuns: Boolean;
    function  msToEvent: Double;
    procedure openIt(Notice: TNotice);
    procedure closeOpen;
    procedure passTime(Ms: Double);
    procedure settle;
    procedure skipOldest;
    procedure calcTurn;
    procedure setShowTime(Value: Integer);
    procedure setMinShowTime(Value: Integer);
    procedure setMaxLag(Value: Integer);
    procedure setReadTurns(Value: Integer);
    procedure setLastTurns(Value: Integer);
  public
    constructor Create;
    destructor Destroy; override;

    procedure Add(CONST Text: string; Kind: TNoticeKind; NowMs: Int64);  { An empty text is ignored }
    procedure Update(NowMs: Int64);                                      { Brings the queue to NowMs. Call it at least when NextEventMs is over }
    function  MarkShown(NowMs: Int64): Boolean;                          { The bar has painted the open notice: its turn starts. FALSE when it had started already }
    function  OpenNotice(Id: Cardinal; NowMs: Int64): Boolean;           { The user clicked a narrow panel. FALSE when there is nothing to open }
    procedure SetPaused(Value: Boolean; NowMs: Int64);                   { Stops the turns (the mouse is over the bar). MaxLag still counts, so the turns after a pause are shorter }
    function  NextEventMs: Integer;                                      { Time from the last call that passed NowMs to the next change. -1 = nothing will change by itself }

    property Count: Integer read getCount;
    property Items[Index: Integer]: TNotice read getItem; default;
    property TurnMs: Double read FTurnMs;                                { The length of the current turn }

    { Times in ms. A value that makes no sense raises EArgumentOutOfRangeException }
    property ShowTime   : Integer read FShowTime    write setShowTime;       { One turn }
    property MinShowTime: Integer read FMinShowTime write setMinShowTime;    { The shortest turn. A smaller ShowTime wins }
    property MaxLag     : Integer read FMaxLag      write setMaxLag;         { The latest moment a notice opens, after its arrival }
    property ReadTurns  : Integer read FReadTurns   write setReadTurns;      { 0 = a read notice goes away at once }
    property LastTurns  : Integer read FLastTurns   write setLastTurns;
  end;


  TNoticeProgress = class
  private
    FText    : string;
    FVisible : Boolean;
    FPinned  : Boolean;
    FLastLine: Int64;
    FHideTime: Integer;
    procedure setHideTime(Value: Integer);
  public
    constructor Create;
    procedure Show(CONST Text: string; NowMs: Int64);        { Replaces the line before }
    procedure Pin;                                           { The area stays until Hide. Before the first line: an empty area }
    procedure Hide;                                          { Also removes the pin }
    procedure Update(NowMs: Int64);
    function  NextEventMs(NowMs: Int64): Integer;            { -1 = it will not hide by itself }

    property Text    : string  read FText;
    property Visible : Boolean read FVisible;
    property Pinned  : Boolean read FPinned;
    property HideTime: Integer read FHideTime write setHideTime;   { ms after the last line }
  end;


CONST
  DefShowTime    = 10000;
  DefMinShowTime =  3000;
  DefMaxLag      = 30000;
  DefReadTurns   = 2;
  DefLastTurns   = 3;
  DefHideTime    = 60000;


IMPLEMENTATION

CONST
  Tolerance = 1E-6;    { Of a turn. The sum of many small steps can stay a little below the limit }


procedure checkMin(Value, Min: Integer; CONST PropName: string);
begin
  if Value < Min
  then raise EArgumentOutOfRangeException.Create(PropName+ ' must be at least '+ IntToStr(Min)+ ', not '+ IntToStr(Value)+ '.');
end;



{-------------------------------------------------------------------------------------------------------------
   TNoticeQueue
-------------------------------------------------------------------------------------------------------------}
constructor TNoticeQueue.Create;
begin
  inherited Create;
  FNotices    := TObjectList<TNotice>.Create(TRUE);
  FShowTime   := DefShowTime;
  FMinShowTime:= DefMinShowTime;
  FMaxLag     := DefMaxLag;
  FReadTurns  := DefReadTurns;
  FLastTurns  := DefLastTurns;
  FTurnMs     := FShowTime;
end;


destructor TNoticeQueue.Destroy;
begin
  FreeAndNil(FNotices);
  inherited Destroy;
end;


procedure TNoticeQueue.Add(CONST Text: string; Kind: TNoticeKind; NowMs: Int64);
VAR Notice, Same: TNotice;
begin
  if Trim(Text) = '' then EXIT;
  Update(NowMs);

  Same:= NIL;
  for Notice in FNotices do
    if Notice.FText = Text then
      begin
        Same:= Notice;
        Break;
      end;

  if Same = NIL
  then
    begin
      Same:= TNotice.Create;
      FNotices.Add(Same);
      Same.FId     := newId;
      Same.FText   := Text;
      Same.FKind   := Kind;
      Same.FRepeats:= 1;
      Same.FArrived:= FClock;
    end
  else
    begin
      Inc(Same.FRepeats);
      if Kind > Same.FKind
      then Same.FKind:= Kind;
      case Same.FState of
        nsOpen:
          if firstWaiting = NIL then openIt(Same);       { Its turn starts again. Not while others wait: a message that repeats for ever would hold the bar }
        nsRead:
          begin
            FNotices.Move(FNotices.IndexOf(Same), FNotices.Count- 1);
            Same.FId     := newId;
            Same.FState  := nsWaiting;
            Same.FArrived:= FClock;
          end;
      end;
    end;

  settle;
end;


procedure TNoticeQueue.Update(NowMs: Int64);
VAR Step: Double;
begin
  while (FClock < NowMs) AND clockRuns do
    begin
      Step:= Min(msToEvent, NowMs- FClock);
      passTime(Step);
      FClock:= FClock+ Step;
      settle;               { Also after the last, partial step: a rounding error can leave a notice a hair below its limit }
    end;

  FClock:= Max(FClock, NowMs);
end;


function TNoticeQueue.MarkShown(NowMs: Int64): Boolean;
begin
  Result:= (FOpen <> NIL) AND NOT FOpen.FShown;
  if Result then
    begin
      Update(NowMs);           { Only moves the clock: an open notice that is not shown stops the turns }
      FOpen.FShown:= TRUE;
      calcTurn;                { The time before the paint has shortened what is left until the deadlines }
    end;
end;


function TNoticeQueue.OpenNotice(Id: Cardinal; NowMs: Int64): Boolean;
VAR Notice, Clicked: TNotice;
begin
  Update(NowMs);

  Clicked:= NIL;
  for Notice in FNotices do
    if Notice.FId = Id
    then Clicked:= Notice;

  Result:= (Clicked <> NIL) AND (Clicked <> FOpen);
  if Result then
    begin
      closeOpen;
      openIt(Clicked);
      settle;
    end;
end;


procedure TNoticeQueue.SetPaused(Value: Boolean; NowMs: Int64);
begin
  Update(NowMs);
  if FPaused <> Value then
    begin
      FPaused:= Value;
      settle;
    end;
end;


function TNoticeQueue.NextEventMs: Integer;
begin
  if clockRuns
  then Result:= Max(0, Ceil(Min(msToEvent, MaxInt)- 0.01))      { 0.01: a rounding error of the age must not add 1 ms }
  else Result:= -1;
end;


{ A paused queue, an empty queue and an open notice that nobody has seen yet do not age }
function TNoticeQueue.clockRuns: Boolean;
begin
  Result:= NOT FPaused
       AND (FNotices.Count > 0)
       AND ((FOpen = NIL) OR FOpen.FShown);
end;


{ Time to the next change, at the current length of a turn. At least one notice is open or read when the clock runs: settle opens a waiting one }
function TNoticeQueue.msToEvent: Double;
VAR
  Notice: TNotice;
  Turns: Double;
begin
  Turns:= MaxInt;
  for Notice in FNotices do
    if Notice.FState = nsRead
    then Turns:= Min(Turns, FReadTurns- Notice.FAge);

  if FOpen <> NIL then
    if firstWaiting <> NIL
    then Turns:= Min(Turns, 1- FOpen.FAge)
    else Turns:= Min(Turns, FLastTurns- FOpen.FAge);

  Result:= Max(0, Turns)* FTurnMs;
end;


procedure TNoticeQueue.passTime(Ms: Double);
VAR Notice: TNotice;
begin
  for Notice in FNotices do
    if Notice.FState <> nsWaiting
    then Notice.FAge:= Notice.FAge+ Ms/ FTurnMs;
end;


{ Does everything that is due now }
procedure TNoticeQueue.settle;
VAR i: Integer;
begin
  { # The open notice }
  if (FOpen <> NIL) AND NOT FPaused then
    if firstWaiting <> NIL
    then
      begin
        if FOpen.FAge >= 1- Tolerance
        then closeOpen;
      end
    else
      if FOpen.FAge >= FLastTurns- Tolerance then
        begin
          FNotices.Remove(FOpen);
          FOpen:= NIL;
        end;

  if (FOpen = NIL) AND (firstWaiting <> NIL)
  then openIt(firstWaiting);

  { # The read notices }
  for i:= FNotices.Count- 1 downto 0 do
    if  (FNotices[i].FState = nsRead)
    AND (FNotices[i].FAge >= FReadTurns- Tolerance)
    then FNotices.Delete(i);

  { # The waiting notices }
  skipOldest;
  calcTurn;
end;


procedure TNoticeQueue.openIt(Notice: TNotice);
begin
  FOpen:= Notice;
  FOpen.FState:= nsOpen;
  FOpen.FAge  := 0;
  FOpen.FShown:= FALSE;
end;


procedure TNoticeQueue.closeOpen;
begin
  if FOpen = NIL then EXIT;       { Only read notices are left }
  FOpen.FState:= nsRead;
  FOpen.FAge  := 0;
  FOpen:= NIL;
end;


procedure TNoticeQueue.skipOldest;
VAR
  Notice: TNotice;
  Waiting: Integer;
begin
  Waiting:= 0;
  for Notice in FNotices do
    if Notice.FState = nsWaiting
    then Inc(Waiting);

  while Waiting > Max(1, FMaxLag DIV shortestTurn) do
    begin
      FNotices.Remove(firstWaiting);
      Dec(Waiting);
    end;
end;


{ The longest turn with which every waiting notice still opens before its deadline (arrival + MaxLag).
  The k-th waiting notice opens after k turns, minus the part of the current turn that is already used. }
procedure TNoticeQueue.calcTurn;
VAR
  Notice: TNotice;
  Used, TurnsToGo: Double;
  Place: Integer;
begin
  if FOpen = NIL
  then Used:= 0
  else Used:= Min(1, FOpen.FAge);

  FTurnMs:= FShowTime;
  Place:= 0;
  for Notice in FNotices do
    if Notice.FState = nsWaiting then
      begin
        Inc(Place);
        TurnsToGo:= Place- Used;
        if TurnsToGo > Tolerance        { Else it opens as soon as the pause ends: the length of this turn does not matter }
        then FTurnMs:= Min(FTurnMs, (Notice.FArrived+ FMaxLag- FClock) / TurnsToGo);
      end;

  FTurnMs:= Max(FTurnMs, shortestTurn);
end;


function TNoticeQueue.shortestTurn: Integer;
begin
  Result:= Min(FMinShowTime, FShowTime);
end;


function TNoticeQueue.firstWaiting: TNotice;
VAR Notice: TNotice;
begin
  for Notice in FNotices do
    if Notice.FState = nsWaiting
    then EXIT(Notice);
  Result:= NIL;
end;


function TNoticeQueue.newId: Cardinal;
begin
  Inc(FLastId);
  Result:= FLastId;
end;


function TNoticeQueue.getCount: Integer;
begin
  Result:= FNotices.Count;
end;


function TNoticeQueue.getItem(Index: Integer): TNotice;
begin
  Result:= FNotices[Index];
end;


procedure TNoticeQueue.setShowTime(Value: Integer);
begin
  checkMin(Value, 1, 'ShowTime');
  FShowTime:= Value;
  settle;
end;


procedure TNoticeQueue.setMinShowTime(Value: Integer);
begin
  checkMin(Value, 1, 'MinShowTime');
  FMinShowTime:= Value;
  settle;
end;


procedure TNoticeQueue.setMaxLag(Value: Integer);
begin
  checkMin(Value, 1, 'MaxLag');
  FMaxLag:= Value;
  settle;
end;


procedure TNoticeQueue.setReadTurns(Value: Integer);
begin
  checkMin(Value, 0, 'ReadTurns');
  FReadTurns:= Value;
  settle;
end;


procedure TNoticeQueue.setLastTurns(Value: Integer);
begin
  checkMin(Value, 1, 'LastTurns');
  FLastTurns:= Value;
  settle;
end;




{-------------------------------------------------------------------------------------------------------------
   TNoticeProgress
-------------------------------------------------------------------------------------------------------------}
constructor TNoticeProgress.Create;
begin
  inherited Create;
  FHideTime:= DefHideTime;
end;


procedure TNoticeProgress.Show(CONST Text: string; NowMs: Int64);
begin
  FText    := Text;
  FVisible := TRUE;
  FLastLine:= NowMs;
end;


procedure TNoticeProgress.Pin;
begin
  FPinned := TRUE;
  FVisible:= TRUE;
end;


procedure TNoticeProgress.Hide;
begin
  FPinned := FALSE;
  FVisible:= FALSE;
  FText   := '';
end;


procedure TNoticeProgress.Update(NowMs: Int64);
begin
  if FVisible AND NOT FPinned AND (NowMs- FLastLine >= FHideTime)
  then Hide;
end;


function TNoticeProgress.NextEventMs(NowMs: Int64): Integer;
begin
  if FVisible AND NOT FPinned
  then Result:= Max(0, FLastLine+ FHideTime- NowMs)
  else Result:= -1;
end;


procedure TNoticeProgress.setHideTime(Value: Integer);
begin
  checkMin(Value, 1, 'HideTime');
  FHideTime:= Value;
end;


end.
