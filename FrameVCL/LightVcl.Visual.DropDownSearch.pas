UNIT LightVcl.Visual.DropDownSearch;

{=============================================================================================================
   2026.03 FINAL
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  A search box with auto-suggest (VCL)
  When you type some text, a dropdown box similar to the Help Insight in Delphi IDE will appear.
  The list is filtered (gets smaller) as the user types in more characters into the searchbox.

  Can be closed with: click, double-click, escape, tab, and enter.
  The list can be navigated with arrow up/down.
  Use PopulateDictionary to add words to your list.

  Also see:
    https://blog.dummzeuch.de/2019/04/28/autocompletion-for-tedits-revisited/
    https://stackoverflow.com/questions/2012208/google-like-edit-combo-control-for-delphi

  Tester:
    C:\Projects\LightSaber\Demo\Tester All Visual Controls
=============================================================================================================}

INTERFACE
USES
   Winapi.Windows, Winapi.Messages,
   System.Classes, System.Types, System.SysUtils, System.Math,
   Vcl.WinXCtrls, Vcl.Controls, Vcl.Forms,
   LightVcl.Visual.ListBox;

TYPE
  TSelectNotifyEvent = procedure (Sender: TObject; SelectedItem: TObject) of object;

  TLightDownSearch= class(TSearchBox)
   private
     FOnEndSearch: TSelectNotifyEvent;
     FWords: TStringList;  // Field to store all items
     FCurrentIndex: Integer;
     FIsNavigating: Boolean;      // True when the user is navigating through the List with the arrow keys
     FCurrentFilter: string;
     lbxSearch: TCubicListBox;    // Dropdown list
     FMaxDropHeight: Integer;
     procedure showDropDown;
     procedure endSearch(Sender: TObject);
     procedure FilterItems;
     procedure HandleArrowKeys(Key: Word);
     procedure WMKillFocus(var Message: TWMKillFocus); message WM_KillFocus;
     procedure SetHost;
   protected
     procedure KeyDown(var Key: Word; Shift: TShiftState); override;
     procedure Change; override;
     procedure Click; override;
   public
     constructor Create(AOwner: TComponent); override;
     procedure  AfterConstruction; override;
     destructor Destroy; override;

     procedure  PopulateDictionary(Words: TStringList);
     procedure  AddDemoStrings;

     function   SelectedString: string;
     function   SelectedObject: TObject;
     function   WordCount: Integer;
   published
     property   AlignWithMargins default TRUE;                                              { The value that Create sets. With the default of TControl (FALSE), a FALSE chosen in the IDE was not saved in the DFM }
     property   OnEndSearch: TSelectNotifyEvent read FOnEndSearch write FOnEndSearch;       { Triggered when the user selected an item from the list }
     property   MaxDropHeight: Integer read FMaxDropHeight write FMaxDropHeight default 50; { In percents }
  end;

procedure Register;



IMPLEMENTATION
USES
   LightCore;



{-------------------------------------------------------------------------------------------------------------
   CONSTRUCTOR
-------------------------------------------------------------------------------------------------------------}
constructor TLightDownSearch.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  // Self
  AlignWithMargins := True;
  TextHint         := 'Search...';    //ToDo: bug: this is not shown

  // New properties
  FWords           := TStringList.Create;  
  FMaxDropHeight   := 50;
  FCurrentIndex    := -1;
  FIsNavigating    := False;
  FCurrentFilter   := '';
end;


{ Creates the dropdown listbox after the main control is fully constructed.
  The listbox is created here (not in Create) because we need Self to be fully initialized first. }
procedure TLightDownSearch.AfterConstruction;
begin
  inherited;

  { No Name on purpose: SaveForm/LoadForm (LightVcl.Common.IniFile.pas) persist every NAMED component, also those owned by a child control.
    This list has no Parent until the user types, and reading its selection needs a window handle, so saving it raised "Control 'lbxSearch' has no parent window" on shutdown. }
  lbxSearch:= TCubicListBox.Create(Self);
  lbxSearch.MultiSelect:= FALSE;
  lbxSearch.Sorted:= TRUE;
  lbxSearch.IntegralHeight:= FALSE;  // Allow partial item visibility at bottom
  lbxSearch.Visible:= FALSE;
  lbxSearch.OnClick:= EndSearch;
  lbxSearch.OnDblClick:= EndSearch;

  Text:= '';
end;


{ This is triggered when we click on a different window/app.
  Alternatively one could use TApplicationEvents.OnMessage but here we simply close the dropdown when the control loses focus. }
procedure TLightDownSearch.WMKillFocus(var Message: TWMKillFocus);
begin
  inherited;
  lbxSearch.Visible := FALSE;  // Close the dropdown when the control loses focus
end;


destructor TLightDownSearch.Destroy;
begin
  FreeAndNil(FWords);
  inherited Destroy;
end;



{-------------------------------------------------------------------------------------------------------------
   Listbox position
-------------------------------------------------------------------------------------------------------------}

{ Sets lbxSearch's Parent to be the top-level form rather than the container (which might be too small).
  Computes the screen coordinates of Self and converts them into the host form's client coordinates. }
procedure TLightDownSearch.SetHost;
const
  DROPDOWN_OFFSET = 2;
var
  Host: TWinControl;
  ScreenPos, HostPos: TPoint;
begin
  if (csDesigning in ComponentState) then EXIT;

  Host:= GetParentForm(Self);
  Assert(Host <> NIL, 'Cannot find hosting form!');

  // Use the bottom left corner of Self (point at 0,Self.Height) to calculate the position.
  ScreenPos:= Self.ClientToScreen(Point(0, Self.Height));
  HostPos:= Host.ScreenToClient(ScreenPos);  // Converts screen coordinates to the form's client coordinates

  lbxSearch.Parent:= Host;
  lbxSearch.Left:= HostPos.X;
  lbxSearch.Top:= HostPos.Y + DROPDOWN_OFFSET;
  lbxSearch.Width:= Self.Width;
end;


{-------------------------------------------------------------------------------------------------------------
   Event Handling
-------------------------------------------------------------------------------------------------------------}
{ Called when the text changes. Filters items and shows the dropdown. }
procedure TLightDownSearch.Change;
begin
  inherited;
  if (csDesigning in ComponentState) then EXIT;

  if NOT FIsNavigating then  // Ignore changes caused by arrow key navigation
  begin
    FCurrentFilter:= Text;  // Update filter with current text

    // Text set by a DFM or by code before the control sits on a form: there is no form to put the list on
    if (csLoading in ComponentState) OR (GetParentForm(Self) = NIL) then EXIT;

    SetHost;                // Ensure dropdown is parented correctly (needed if user tabs into the control)
    FilterItems;

    // Text set by code while the user is in another control: nothing would close the list again, it closes when this control loses the focus
    if Focused
    then showDropDown;
  end;
end;


{ Toggles the dropdown visibility. Opens and populates it if closed, closes it if open. }
procedure TLightDownSearch.Click;
begin
  inherited;
  if (csDesigning in ComponentState) then EXIT;

  if lbxSearch.Visible
  then lbxSearch.Visible:= FALSE
  else
    begin
      SetHost;
      FilterItems;
      showDropDown;
    end;
end;


{ Shows the dropdown list if there are matching items. Hides it otherwise.
  Adjusts the dropdown height based on item count, limited by MaxDropHeight. }
procedure TLightDownSearch.showDropDown;
var
  HostForm: TCustomForm;
begin
  if lbxSearch.Items.Count > 0
  then
    begin
      HostForm:= GetParentForm(Self);
      if HostForm <> NIL
      then lbxSearch.SetHeightAuto(FMaxDropHeight, HostForm);  // Resize based on item count, limited by MaxDropHeight
      lbxSearch.Visible:= TRUE;
      lbxSearch.BringToFront;
    end
  else
    lbxSearch.Visible:= FALSE;  // Close the list box if user's text does not match any words.
end;



{ Completes the search operation: copies selected item to the edit text, fires OnEndSearch event, and closes the dropdown.
  If no item is selected (ItemIndex < 0), only closes the dropdown. }
procedure TLightDownSearch.EndSearch(Sender: TObject);
VAR
  ItemText: string;
  ItemObj: TObject;
begin
  if (lbxSearch.ItemIndex >= 0) then
    begin
      // This handles when the user clicks an item in the list
      ItemText:= lbxSearch.SelectedItem;
      ItemObj := lbxSearch.SelectedObject;

      // FIsNavigating: Change must not filter the list again. It would select the first item that contains ItemText, which can be another item.
      FIsNavigating:= TRUE;
      TRY
        Self.Text:= ItemText;
      FINALLY
        FIsNavigating:= FALSE;
      END;
      FCurrentFilter:= ItemText;
      FCurrentIndex := -1;     // The next arrow key starts from the item that was picked now, not from the last one reached with the arrows

      if Assigned(FOnEndSearch)
      then FOnEndSearch(Self, ItemObj);
    end;

  lbxSearch.Visible := FALSE;
end;


{-------------------------------------------------------------------------------------------------------------
   Key press
-------------------------------------------------------------------------------------------------------------}

{ Handles special keys: Escape (cancel), Enter (confirm selection), arrows (navigate), Tab (close). }
procedure TLightDownSearch.KeyDown(var Key: Word; Shift: TShiftState);
begin
  inherited;
  case Key of

    VK_ESCAPE:   // Cancel search on Escape
      begin
        lbxSearch.Visible := False;
        FCurrentFilter := '';
        FilterItems;
        Key := 0;  // Consume the key
      end;

    VK_RETURN:
      if lbxSearch.Visible and (lbxSearch.ItemIndex >= 0) then
      begin
        EndSearch(Self);
        Key := 0;
      end;

    VK_UP, VK_DOWN:
      begin
        HandleArrowKeys(Key);
        Key := 0; // Consume the key
      end;

    VK_TAB:  // 'Tab' key
      begin
        lbxSearch.Visible := False;
        FCurrentFilter := Text;
      end;

    else
      FIsNavigating := FALSE;
  end;
end;


{ Handles Up/Down arrow navigation through the filtered list.
  Wraps around at list boundaries (end->start, start->end).
  Updates the edit text and listbox selection to match. }
procedure TLightDownSearch.HandleArrowKeys(Key: Word);
var
  ItemCount: Integer;
begin
  // The user tabbed into the control and pressed an arrow before typing anything: the list has no host yet and is empty
  if lbxSearch.Parent = NIL then
  begin
    SetHost;
    FilterItems;
  end;

  ItemCount := lbxSearch.Items.Count;
  if ItemCount = 0 then EXIT;

  FIsNavigating := True;
  try
    // If no current index, try to use the listbox's current selection.
    if FCurrentIndex < 0
    then FCurrentIndex := max(lbxSearch.ItemIndex, 0);

    case Key of
      VK_UP:   FCurrentIndex := (FCurrentIndex - 1 + ItemCount) mod ItemCount;
      VK_DOWN: FCurrentIndex := (FCurrentIndex + 1) mod ItemCount;
    end;

    Text := lbxSearch.Items[FCurrentIndex];
    SelectAll;

    // If the dropdown list box was not open open it now
    showDropDown;

    // Update listbox selection to match new index.
    lbxSearch.ItemIndex := FCurrentIndex;
  finally
    FIsNavigating := False;
  end;
end;



{-------------------------------------------------------------------------------------------------------------
   Filtering
-------------------------------------------------------------------------------------------------------------}

{ Show only the items that match what the user typed.
  Populates lbxSearch with items from FWords that contain FCurrentFilter (case-insensitive). }
procedure TLightDownSearch.FilterItems;
var
  i: Integer;
begin
  if (lbxSearch = NIL) OR (csDesigning in ComponentState) then EXIT;
  if lbxSearch.Parent = NIL then EXIT;   // The list was never opened (Escape can be the first key). Its Items need a window handle, and SetHost was not called yet.

  lbxSearch.Items.BeginUpdate;
  try
    lbxSearch.Items.Clear;
    for i:= 0 to FWords.Count - 1 do
      if (FCurrentFilter = '')
      OR (PosInsensitive(FCurrentFilter, FWords[i]) > 0)  // PosInsensitive handles case-insensitivity
      then lbxSearch.Items.AddObject(FWords[i], FWords.Objects[i]);
  finally
    lbxSearch.Items.EndUpdate;
  end;

  i:= lbxSearch.FindItem(FCurrentFilter);
  if i >= 0
  then lbxSearch.SelectItemSafe(i)       // The text is exactly this item. The first item can be another one that only contains the text ('Big Queen' before 'Queen').
  else lbxSearch.SelectFirstItem;
  FCurrentIndex:= -1;  // Reset current index when filtering
end;




{-------------------------------------------------------------------------------------------------------------
   Population
-------------------------------------------------------------------------------------------------------------}

{ Populates the search dictionary with the given words.
  Note: If the source TStringList has associated Objects, they are copied but not owned.
  The caller is responsible for managing the lifetime of those objects. }
procedure TLightDownSearch.PopulateDictionary(Words: TStringList);
begin
  FWords.Assign(Words);
end;


procedure TLightDownSearch.AddDemoStrings;
begin
  VAR TSL:= GetRockBands;
  TRY
    PopulateDictionary(TSL);
  FINALLY
    FreeAndNil(TSL);
  END;
end;


{-------------------------------------------------------------------------------------------------------------
   ACCESS
-------------------------------------------------------------------------------------------------------------}
{ Both return nothing until the user opens the list for the first time: lbxSearch has no Parent before that, and reading its selection would raise 'Control has no parent window' }
function TLightDownSearch.SelectedObject: TObject;
begin
  if lbxSearch.Parent = NIL then EXIT(NIL);
  Result:= lbxSearch.SelectedObject;
end;


function TLightDownSearch.SelectedString: string;
begin
  if lbxSearch.Parent = NIL then EXIT('');

  if lbxSearch.ItemIndex >= 0
  then Result := lbxSearch.Items[lbxSearch.ItemIndex]
  else Result := '';
end;


function TLightDownSearch.WordCount: Integer;
begin
  Result:= FWords.Count;
end;


{-------------------------------------------------------------------------------------------------------------
   Registration
-------------------------------------------------------------------------------------------------------------}

procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TLightDownSearch]);
end;


end.
