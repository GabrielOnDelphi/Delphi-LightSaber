UNIT LightVcl.Common.DropFiles;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Lets a window control accept files that the user drops on it from Explorer.
   It works with every TWinControl, without a new class for the control: it takes the place of its WindowProc.

   Example:
      Drop:= TFileDropTarget.Create(Panel1,
        procedure(CONST FileNames: TArray<string>)
        begin
          OpenFiles(FileNames);
        end);
      ...
      FreeAndNil(Drop);

   Windows gives the drop to the window under the mouse. A child window of the control needs a TFileDropTarget of its own.

   Free it before or after the control, both work.
   When other code replaces the WindowProc of the same control later, that code must put it back before the TFileDropTarget is freed.

   https://learn.microsoft.com/en-us/windows/win32/api/shellapi/nf-shellapi-dragacceptfiles
   Tester: c:\Projects\LightSaber\UnitTesting\Test.LightVcl.Common.DropFiles.pas
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, Winapi.Messages, Winapi.ShellAPI, System.Classes, Vcl.Controls;

TYPE
  TFilesDropped = reference to procedure(CONST FileNames: TArray<string>);      { Full paths of files and folders, at least one }

  TFileDropTarget = class(TComponent)
  private
    FControl: TWinControl;             { NIL after the control was freed }
    FOldProc: TWndMethod;
    FOnDrop : TFilesDropped;
    procedure newProc(VAR Msg: TMessage);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(aControl: TWinControl; CONST aOnDrop: TFilesDropped); reintroduce;
    destructor Destroy; override;
    property Control: TWinControl read FControl;      { NIL after the control was freed }
  end;


IMPLEMENTATION


{ Reads the names, and gives the memory of the drop back to Windows }
function takeNames(Drop: HDROP): TArray<string>;
VAR
  Text: string;
  i: Integer;
begin
  Result:= [];
  TRY
    for i:= 0 to Integer(DragQueryFile(Drop, $FFFFFFFF, NIL, 0)) - 1 do
     begin
      SetLength(Text, DragQueryFile(Drop, i, NIL, 0));
      DragQueryFile(Drop, i, PChar(Text), Length(Text) + 1);
      Result:= Result + [Text];
     end;
  FINALLY
    DragFinish(Drop);
  END;
end;


constructor TFileDropTarget.Create(aControl: TWinControl; CONST aOnDrop: TFilesDropped);
begin
  Assert(aControl <> NIL, 'TFileDropTarget: the control is NIL');
  inherited Create(NIL);
  FControl:= aControl;
  FOnDrop := aOnDrop;
  FControl.FreeNotification(Self);
  FOldProc:= FControl.WindowProc;
  FControl.WindowProc:= newProc;
  if FControl.HandleAllocated
  then DragAcceptFiles(FControl.Handle, TRUE);
end;


destructor TFileDropTarget.Destroy;
begin
  if FControl <> NIL then
   begin
    FControl.WindowProc:= FOldProc;
    if FControl.HandleAllocated
    then DragAcceptFiles(FControl.Handle, FALSE);
   end;
  inherited Destroy;
end;


procedure TFileDropTarget.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) AND (AComponent = FControl)
  then FControl:= NIL;
end;


procedure TFileDropTarget.newProc(VAR Msg: TMessage);
VAR Names: TArray<string>;
begin
  if Msg.Msg = WM_DROPFILES then
   begin
    Msg.Result:= 0;
    Names:= takeNames(HDROP(Msg.WParam));
    if Names <> NIL
    then FOnDrop(Names);
    EXIT;
   end;
  FOldProc(Msg);
  if Msg.Msg = WM_CREATE                       { The VCL makes a window again after some changes, such as a new skin }
  then DragAcceptFiles(FControl.Handle, TRUE);
end;


end.
