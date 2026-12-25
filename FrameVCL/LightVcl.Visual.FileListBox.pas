UNIT LightVcl.Visual.FileListBox;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com 
--------------------------------------------------------------------------------------------------------------

  Improvements:
     DelDeletesFile  - The "Del" key sends the selected files to the Recycle Bin (all of them, when MultiSelect is on)
     DelShowConfirm  - Shows one confirmation box before deleting. For several files it names their number
     DeselectAll
     SelectFirstItem
     SelectItemClick - Deselect all current items and select specified item then simulate a click on it
     SelectItem      - Deselect all current items and select specified item
     SelectedItem
     SimulateClickCurItem - Simulate a click on current item
     OnChangeEx      - Triggers whenever:
                           * A new file was selected
                           * The folder was changed.
                        Also returns as OUT variable the currently selected item and the previously selected item
}

{.$WARN UNIT_PLATFORM OFF}   {Silence the 'W1005 Unit Vcl.FileCtrl is specific to a platform' warning }

INTERFACE

USES
   Winapi.Windows, System.SysUtils, System.Classes, System.Types,
   Vcl.Controls, Vcl.FileCtrl;

TYPE
  TOnSelChanged = procedure (Sender: TObject; OUT CurrentItem, PreviousItem: Integer) of object;

  TLightFileList= class(TFileListBox)
   private
     FDeleteFile: Boolean;
     FDelConfirm: Boolean;
     FLastSel: Integer;
     FBeforeDelete: TNotifyEvent;
     FAfterDelete: TNotifyEvent;
     FHintItemAu: Boolean;
     procedure focusFirstSelected;
     procedure CMHintShow(VAR Message: TCMHintShow); message CM_HINTSHOW;
   protected
     FOnSelChanged : TOnSelChanged;
   protected
     procedure Change; override;
     function  confirmDelete(CONST Question: string): Boolean; virtual;                                 { Asks the user. A unit test overrides it, because a test cannot answer a box }
   public
     constructor Create(AOwner: TComponent); override;
     { Selection }
     function  MoveSelectionUp : Boolean;                                                               { Returns true if it succesfully moved the selection }
     function  MoveSelectionDwn: Boolean;
     procedure InvertSelection;
     procedure DeselectAll;
     procedure SelectFirstItem;
     procedure SelectItemClick(CONST ItemPos: Integer);                                                 { Deselect all current items and select specified item then simulate a click on it }
     procedure SimulateClickCurItem;                                                                    { Simulate a click on current item }
     procedure SimulateClickCurItemForce;                                                               { Simulate a click on current item. If no item is selected, then select the first on  }
     procedure SelectItem     (CONST ItemPos: Integer);    overload;                                    { Deselect all current items and select specified item }
     procedure SelectItem     (ItemName: string);          overload;                                    { Select specified item. Full path accepted (will be stripped) }
     function  SelectionCount: Integer;                                                                 { Returns the number of selected items }
     function  SelectedItem: string;
     { Delete file }
     procedure DeleteCurrentFile;                                                                       { To Recycle Bin }
     procedure DeleteSelectedFiles;                                                                     { All selected files, to Recycle Bin, after one question }
     procedure DeleteSelectedAndFocus;
     procedure KeyUp          (VAR Key: Word; Shift: TShiftState); override;
     procedure ReadFileNames;  override;
   published
     property HintItemAuto   : Boolean        read FHintItemAu    Write FHintItemAu default TRUE;       { show the item under cursor as hint }
     property OnChangeEx     : TOnSelChanged  read FOnSelChanged  write FOnSelChanged;                  { Takes place when the user selects a new file }
     property OnBeforeDelete : TNotifyEvent   read FBeforeDelete  write FBeforeDelete;
     property OnAfterDelete  : TNotifyEvent   read FAfterDelete   write FAfterDelete;
     property DelDeletesFile : Boolean        read FDeleteFile    write FDeleteFile default TRUE;       { If TRUE, pressing the Delete key deletes the selected files from disk (Recycle Bin); if FALSE, the Delete key does nothing }
     property DelShowConfirm : Boolean        read FDelConfirm    write FDelConfirm default TRUE;       { Shows one confirmation box before deleting }
  end;

procedure Register;



IMPLEMENTATION
USES
   LightCore, LightCore.IO, LightVcl.Common.Dialogs, LightVcl.Common.IO;



constructor TLightFileList.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FDeleteFile:= TRUE;
  FDelConfirm:= TRUE;
  FHintItemAu:= TRUE;
  FLastSel:= -1;
  Hint:= 'Press the "Delete" key to delete the selected files from disk.';
end;

procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TLightFileList]);
end;




{--------------------------------------------------------------------------------------------------
   UPDATE
--------------------------------------------------------------------------------------------------}
procedure TLightFileList.ReadFileNames;                                                            { This makes the control to keep the current file selected when updating }
VAR SelItem: string;
begin
 { Mask, FileType and Directory call this also before the control has a window. The inherited routine then does nothing, and CreateWnd reads the files later.
   SelectedItem reads ItemIndex, which would create the window too early, or raise when there is no Parent. }
 if NOT HandleAllocated then
  begin
   inherited;
   EXIT;
  end;

 SelItem:= SelectedItem;
 inherited;                                                                                        { Refresh content }
 SelectItem(SelItem);                                                                              { Restore selection }
end;





{--------------------------------------------------------------------------------------------------
   DO SELECT ITEM
--------------------------------------------------------------------------------------------------}

procedure TLightFileList.SelectFirstItem;
begin
 if Count> 0
 then SelectItem(0);
end;


procedure TLightFileList.SelectItem(CONST ItemPos: Integer);                                       { Deselect all current items and select specified item }
begin
 Assert(ItemPos> -1);
 Assert(ItemPos< Count, 'TLightFileList.SelectItem ItemPos< Count');
 //del  Don't use: if ItemIndex= ItemPos then EXIT; - not reliable because on exit itemindex=itempos

 DeselectAll;
 if ItemPos< Count then
  begin
   Selected[ItemPos]:= TRUE;
   ItemIndex:= ItemPos;
   if Assigned(FOnChange) then FOnChange(Self);
  end;
end;


procedure TLightFileList.SelectItem(ItemName: string);                                       { Select specified item. Full path is accepted (will be stripped to filename) }
VAR i: Integer;
begin
 if Count<= 0 then EXIT;                                                                           { No files in list }

 ItemName:= ExtractFileName(ItemName);
 if SameText(SelectedItem, ItemName)                                                               { If the item is already selected, ignore it }
 then EXIT;

 for i:= 0 to Count-1 DO
  if SameText(Items[i], ItemName) then
   begin
     SelectItem(i);
     Break;
   end;
end;


procedure TLightFileList.SelectItemClick(CONST ItemPos: Integer);                                  { Deselect all current items, select specified item then simulate a click on it }
begin
 if Count> 0 then
  begin
   SelectItem(ItemPos);
   Click;
  end;
end;


procedure TLightFileList.SimulateClickCurItem;                                                     { Simulate a click on current item  }
begin
 if ItemIndex>= 0
 then Click;
end;


procedure TLightFileList.SimulateClickCurItemForce;                                                { Simulate a click on current item. If no item is selected, then select the first on  }
begin
 if Count= 0 then EXIT;

 if SelectionCount= 0
 then SelectFirstItem;
 Click;
end;



{--------------------------------------------------------------------------------------------------
   SELECTION
--------------------------------------------------------------------------------------------------}
function TLightFileList.SelectedItem: string;                                                      { Returns the selected item }
begin
 if (ItemIndex >= 0) AND (ItemIndex < Count)
 then Result:= Items[ItemIndex]
 else Result:= '';
end;


procedure TLightFileList.InvertSelection;
VAR i: Integer;
begin
 for i:= 0 to Count-1 DO
  Selected[i]:= NOT Selected[i];
end;


procedure TLightFileList.DeselectAll;
VAR i: Integer;
begin
 for i:= 0 to Count-1 DO
  Selected[i]:= FALSE;
end;


function TLightFileList.SelectionCount: Integer;                                                   { Returns the number of selected items }
VAR i: Integer;
begin
 Result:= 0;
 for i:= 0 to Count-1 DO
  if Selected[i] then Inc(Result);
end;





{--------------------------------------------------------------------------------------------------
   MOVE SELECTION
--------------------------------------------------------------------------------------------------}
function TLightFileList.MoveSelectionUp : Boolean;                                                 { Returns true if it succesfully moved the selection }
VAR temp, PrevItem: Integer;
begin
 Result:= (Items.Count> 0) AND (ItemIndex> 0);                                                     { If first item is already selected, cannot move up }
 if NOT Result then EXIT;

 PrevItem:= ItemIndex;
 SelectItem(ItemIndex-1);

 temp:= ItemIndex;
 if Assigned(FOnSelChanged)
 then FOnSelChanged(Self, temp, PrevItem);
end;


function TLightFileList.MoveSelectionDwn: Boolean;
VAR temp, PrevItem: Integer;
begin
 Result:= (Items.Count> 0) AND (ItemIndex< Items.Count-1);                                         { The selection is already on the last row }
 if NOT Result then EXIT;

 PrevItem:= ItemIndex;
 SelectItem(ItemIndex+1);

 temp:= ItemIndex;
 if Assigned(FOnSelChanged)
 then FOnSelChanged(Self, temp, PrevItem);
end;




{--------------------------------------------------------------------------------------------------
   SELECTION CHANGED
--------------------------------------------------------------------------------------------------}
procedure TLightFileList.Change;
VAR temp: Integer;
begin
  temp:= ItemIndex;

  if (Count>0)
  AND (FLastSel<> ItemIndex)
  AND Assigned(FOnSelChanged)
  then FOnSelChanged(Self, temp, FLastSel);
  FLastSel:= ItemIndex;
  inherited Change;
end;





(*
procedure TLightFileList.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
VAR PrevItem: Integer;
begin
 PrevItem:= ItemIndex;
 inherited; x
 if (Count> 0)
 AND ( PrevItem<> ItemIndex )                                                                      { Clicked on an item different from the currently selected one
 AND Assigned(FOnSelChanged)
 then FOnSelChanged(Self, PrevItem);
end;

procedure TLightFileList.KeyDown(VAR Key: Word; Shift: TShiftState);
begin
 inherited KeyDown(Key, Shift);
 if (Count> 0) AND ( (Key= VK_DOWN) OR (Key= VK_UP) )                                              { Pressed Up/Down arrow key? }
 then
   if Assigned(FOnSelChanged)
   then FOnSelChanged(Self);
end; *)





{--------------------------------------------------------------------------------------------------
   DELETE ITEMS
--------------------------------------------------------------------------------------------------}
procedure TLightFileList.KeyUp(VAR Key: Word; Shift: TShiftState);
begin
 if (Key= VK_DELETE)                                                            { User pressed DELETE key ? }
 AND DelDeletesFile then
   if MultiSelect
   then DeleteSelectedFiles
   else DeleteCurrentFile;

 inherited;
end;


function TLightFileList.confirmDelete(CONST Question: string): Boolean;
begin
 Result:= MesajYesNo(Question);
end;


{ Moves the focus rectangle to the first selected file. In MultiSelect mode ItemIndex is the focus rectangle and does not change the selection }
procedure TLightFileList.focusFirstSelected;
VAR i: Integer;
begin
 for i:= 0 to Count-1 DO
  if Selected[i] then
   begin
    ItemIndex:= i;
    EXIT;
   end;
end;


{ Delete current item from disk without refreshing the listbox.
  This is useful because in case of a large folder, re-reading the files in the folder could take a while.
  Deletes to Recycle Bin.
  With several files selected (MultiSelect) it deletes only the one with the focus rectangle. The others stay selected, and the first of them gets the focus rectangle. }
procedure TLightFileList.DeleteCurrentFile;
VAR
  CurItem: Integer;
  DelFile: string;
begin
 if (Count < 1) then EXIT;

 if FileExistsMsg(FileName) then
  begin
    { Event - Before delete }
    if Assigned(FBeforeDelete)
    then FBeforeDelete(Self);

    CurItem:= ItemIndex;                                                                         { After the event, which can select another file }
    DelFile:= FileName;

    { Delete to recycle }
    if NOT RecycleItem(DelFile, TRUE, DelShowConfirm) then
     begin
      MessageWarning('File not deleted.'+ CRLFw+ DelFile);
      EXIT;                                                                                      { The file is still on disk, so it stays in the list }
     end;

    { Not DeleteSelected: with MultiSelect it would also remove the other selected files, which are still on disk.
      The name is checked because the confirmation box lets the program work on: it can have read the folder again in the meantime. }
    if (CurItem < Count)
    AND SameText(Items[CurItem], ExtractFileName(DelFile))
    then Items.Delete(CurItem);

    { Move cursor to next file }
    if MultiSelect AND (SelectionCount > 0)
    then focusFirstSelected                                                    { Not Selected[CurItem]: it would add a file that the user did not select }
    else
     begin
      if CurItem>= Count
      then CurItem:= Count-1;
      if Count > 0
      then Selected[CurItem]:= TRUE;                                           { Move cursor to next line }
     end;

    { Event - After delete }
    if Assigned(FAfterDelete)
    then FAfterDelete(Self);
  end;
end;


{ Sends every selected file to the Recycle Bin after one question, without refreshing the listbox.
  Selected folders and drives (FileType can show them) are skipped.
  A file that could not be deleted stays in the list, selected. }
procedure TLightFileList.DeleteSelectedFiles;
VAR
  Files: TStringList;                                                                            { Full paths }
  Question, Question2: string;
  i, FirstPos, Total: Integer;
begin
 if SelectionCount = 0 then EXIT;

 { Event - Before delete }
 if Assigned(FBeforeDelete)
 then FBeforeDelete(Self);

 Files:= TStringList.Create;
 TRY
   FirstPos:= -1;                                                                                { After the event, which can change the selection }
   for i:= 0 to Count-1 DO
    if Selected[i]
    AND FileExists(IncludeTrailingPathDelimiter(Directory)+ Items[i]) then
     begin
      Files.Add(IncludeTrailingPathDelimiter(Directory)+ Items[i]);
      if FirstPos < 0 then FirstPos:= i;
     end;
   Total:= Files.Count;
   if Total = 0 then EXIT;

   if DelShowConfirm then
    begin
     if Total = 1
     then Question:= 'Delete the file "'+ ExtractFileName(Files[0])+ '"?'
     else Question:= 'Delete the '+ IntToStr(Total)+ ' selected files?';
     if DriveHasRecycleBin(Files[0])
     then Question2:= 'You can get deleted files back from the Recycle Bin.'
     else Question2:= 'This drive has no Recycle Bin: you cannot get deleted files back!';
     if NOT confirmDelete(Question+ CRLFw+ Question2) then EXIT;
    end;

   RecycleItem(String.Join(#0, Files.ToStringArray), TRUE, FALSE);                               { The disk decides below what was deleted: with several files the answer of Windows does not say which }

   { Remove from the list only the files that are gone. The full path is compared because the question box lets the program work on: it can show another folder in the meantime }
   for i:= Files.Count-1 downto 0 DO
    if FileExists(Files[i])
    then Files.Delete(i);
   for i:= Count-1 downto 0 DO
    if Files.IndexOf(IncludeTrailingPathDelimiter(Directory)+ Items[i]) >= 0
    then Items.Delete(i);

   if Files.Count < Total
   then MessageWarning(IntToStr(Total- Files.Count)+ ' of '+ IntToStr(Total)+ ' files not deleted.');
   if Files.Count = 0 then EXIT;

   { Move cursor to next file }
   if SelectionCount > 0
   then focusFirstSelected
   else
    if Count > 0 then
     begin
      if FirstPos >= Count
      then FirstPos:= Count-1;
      Selected[FirstPos]:= TRUE;
      ItemIndex:= FirstPos;
     end;
 FINALLY
   FreeAndNil(Files);
 END;

 { Event - After delete }
 if Assigned(FAfterDelete)
 then FAfterDelete(Self);
end;


procedure TLightFileList.DeleteSelectedAndFocus;  { Delete selected item (not file) }
VAR CurItem: Integer;
begin
 if (Count < 1) then EXIT;

 CurItem:= ItemIndex;
 if CurItem < 0 then EXIT;                                                                    { Nothing selected. Selected[-1] raises "List index out of bounds" }
 DeleteSelected;                                                                             { Delete list box item }

 { Move cursor to next file }
 if CurItem>= Count then CurItem:= Count-1;
 if Count > 0 then Selected[CurItem]:= TRUE;                                             { Move cursor to next line }
end;









{ Shows the name of the file under the mouse. Below the last file the control shows its own Hint }
procedure TLightFileList.CMHintShow(VAR Message: TCMHintShow);
VAR i: Integer;
begin
 inherited;
 if NOT HintItemAuto OR (Items.Count = 0) then EXIT;

 i:= ItemAtPos(Message.HintInfo.CursorPos, TRUE);
 if i >= 0 then
  begin
   Message.HintInfo.HintStr   := Items[i];
   Message.HintInfo.CursorRect:= ItemRect(i);                                                      { Outside this rectangle the VCL asks again }
  end
 else
   Message.HintInfo.CursorRect.Top:= ItemRect(Items.Count-1).Bottom;
end;



end.
