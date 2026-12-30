UNIT Test.LightVcl.Common.DropFiles;

{=============================================================================================================
   Unit tests for LightVcl.Common.DropFiles.pas
   The drop is made by hand: the memory block that Explorer sends (DROPFILES), in a WM_DROPFILES message. No window is shown.
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, Winapi.Messages, System.SysUtils,
  DUnitX.TestFramework,
  Vcl.Forms, Vcl.Controls,
  LightVcl.Common.DropFiles;

TYPE
  { Counts the drops that reach the control itself }
  TDropPanel = class(TCustomControl)
  private
    procedure WMDropFiles(VAR Msg: TMessage); message WM_DROPFILES;
    procedure WMUser     (VAR Msg: TMessage); message WM_USER + 5;
  public
    OwnDrops: Integer;
    function  Accepts: Boolean;
    procedure MakeWindowAgain;
  end;

  [TestFixture]
  TTestFileDropTarget = class
  private
    FForm  : TForm;
    FPanel : TDropPanel;
    FTarget: TFileDropTarget;
    FNames : string;                   { 'a|b;' for one drop of two files }
    FDrops : Integer;
    procedure makeTarget;
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure Drop_GivesAllNames;
    [Test] procedure Drop_FreesTheMemory;
    [Test] procedure EmptyDrop_NoEvent;
    [Test] procedure OtherMessage_ReachesTheControl;
    [Test] procedure WindowThere_AcceptsFiles;
    [Test] procedure WindowMadeLater_AcceptsFiles;
    [Test] procedure WindowMadeAgain_AcceptsFiles;
    [Test] procedure Freed_TheControlIsAsBefore;
    [Test] procedure ControlFreedFirst_NoFault;
  end;


IMPLEMENTATION

USES
  Winapi.ShlObj;


{ TDropPanel }

procedure TDropPanel.WMDropFiles(VAR Msg: TMessage);
begin
  Inc(OwnDrops);
end;


procedure TDropPanel.WMUser(VAR Msg: TMessage);
begin
  Msg.Result:= Msg.WParam + 1;
end;


function TDropPanel.Accepts: Boolean;
begin
  Result:= GetWindowLong(Handle, GWL_EXSTYLE) AND WS_EX_ACCEPTFILES <> 0;
end;


procedure TDropPanel.MakeWindowAgain;
begin
  RecreateWnd;
  HandleNeeded;
end;


{ TTestFileDropTarget }

function MakeDrop(CONST Names: array of string): HGLOBAL;
VAR
  Head: PDropFiles;
  List, Name: string;
begin
  List:= '';
  for Name in Names do
    List:= List + Name + #0;
  List:= List + #0;
  Result:= GlobalAlloc(GMEM_MOVEABLE OR GMEM_ZEROINIT, SizeOf(TDropFiles) + Length(List) * SizeOf(Char));
  Head:= GlobalLock(Result);
  Head.pFiles:= SizeOf(TDropFiles);
  Head.fWide := TRUE;
  Move(PChar(List)^, PByte(Head)[SizeOf(TDropFiles)], Length(List) * SizeOf(Char));
  GlobalUnlock(Result);
end;


procedure TTestFileDropTarget.Setup;
begin
  FNames:= '';
  FDrops:= 0;
  FTarget:= NIL;
  FForm:= TForm.CreateNew(NIL);
  FPanel:= TDropPanel.Create(FForm);
  FPanel.Parent:= FForm;
end;


procedure TTestFileDropTarget.TearDown;
begin
  FreeAndNil(FTarget);
  FreeAndNil(FForm);
end;


procedure TTestFileDropTarget.makeTarget;
begin
  FTarget:= TFileDropTarget.Create(FPanel,
    procedure(CONST FileNames: TArray<string>)
    begin
      Inc(FDrops);
      FNames:= FNames + string.Join('|', FileNames) + ';';
    end);
end;


procedure TTestFileDropTarget.Drop_GivesAllNames;
VAR Long: string;
begin
  makeTarget;
  Long:= 'C:\' + StringOfChar('x', 400) + '.txt';
  FPanel.Perform(WM_DROPFILES, MakeDrop(['C:\Two words\a.txt', 'C:\'#$0103#$4E2D'.txt', Long]), 0);
  Assert.AreEqual('C:\Two words\a.txt|C:\'#$0103#$4E2D'.txt|' + Long + ';', FNames);
  FPanel.Perform(WM_DROPFILES, MakeDrop(['C:\b.txt']), 0);
  Assert.AreEqual(2, FDrops);
  Assert.AreEqual(0, FPanel.OwnDrops);
end;


procedure TTestFileDropTarget.Drop_FreesTheMemory;
VAR Drop: HGLOBAL;
begin
  makeTarget;
  Drop:= MakeDrop(['C:\a.txt']);
  Assert.AreNotEqual<Cardinal>(GMEM_INVALID_HANDLE, GlobalFlags(Drop), 'Precondition');
  FPanel.Perform(WM_DROPFILES, Drop, 0);
  Assert.AreEqual<Cardinal>(GMEM_INVALID_HANDLE, GlobalFlags(Drop));
end;


procedure TTestFileDropTarget.EmptyDrop_NoEvent;
begin
  makeTarget;
  FPanel.Perform(WM_DROPFILES, MakeDrop([]), 0);
  Assert.AreEqual(0, FDrops);
end;


procedure TTestFileDropTarget.OtherMessage_ReachesTheControl;
begin
  makeTarget;
  Assert.AreEqual<Integer>(42, FPanel.Perform(WM_USER + 5, 41, 0));
end;


procedure TTestFileDropTarget.WindowThere_AcceptsFiles;
begin
  FPanel.HandleNeeded;
  Assert.IsFalse(FPanel.Accepts, 'Precondition');
  makeTarget;
  Assert.IsTrue(FPanel.Accepts);
end;


procedure TTestFileDropTarget.WindowMadeLater_AcceptsFiles;
begin
  Assert.IsFalse(FPanel.HandleAllocated, 'Precondition');
  makeTarget;
  Assert.IsFalse(FPanel.HandleAllocated, 'the target makes no window');
  FPanel.HandleNeeded;
  Assert.IsTrue(FPanel.Accepts);
end;


procedure TTestFileDropTarget.WindowMadeAgain_AcceptsFiles;
VAR Old: HWND;
begin
  FPanel.HandleNeeded;
  makeTarget;
  Old:= FPanel.Handle;
  FPanel.MakeWindowAgain;
  Assert.IsFalse(IsWindow(Old), 'Precondition: a new window');
  Assert.IsTrue(FPanel.Accepts);
end;


procedure TTestFileDropTarget.Freed_TheControlIsAsBefore;
VAR Drop: HGLOBAL;
begin
  FPanel.HandleNeeded;
  makeTarget;
  FreeAndNil(FTarget);
  Assert.IsFalse(FPanel.Accepts, 'it accepts no files any more');
  Drop:= MakeDrop(['C:\a.txt']);
  FPanel.Perform(WM_DROPFILES, Drop, 0);
  GlobalFree(Drop);
  Assert.AreEqual(1, FPanel.OwnDrops, 'the message goes to the control');
  Assert.AreEqual(0, FDrops);
end;


procedure TTestFileDropTarget.ControlFreedFirst_NoFault;
begin
  FPanel.HandleNeeded;
  makeTarget;
  Assert.IsTrue(FTarget.Control = FPanel, 'not connected');
  FreeAndNil(FPanel);
  Assert.IsTrue(FTarget.Control = NIL, 'the target still points to the freed control');
  Assert.WillNotRaiseAny(procedure begin FreeAndNil(FTarget) end);
  Assert.IsNull(FTarget);
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestFileDropTarget);

end.
