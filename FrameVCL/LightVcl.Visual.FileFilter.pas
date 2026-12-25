UNIT LightVcl.Visual.FileFilter;

{=============================================================================================================
   2026.12.22
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

   Allows access to Change method which I need to call after I load the controls from IniFile

   Keeps the chosen entry when Windows makes the box again (the box moves to another form, a skin change):
   TFilterComboBox.CreateWnd fills the box anew and selects the first entry, without OnChange.
-----------------------------------------------------------------------------------------------------------------------}

INTERFACE  {$WARN UNIT_PLATFORM OFF}

USES
   System.Classes, vcl.filectrl;

TYPE
  TLightFilterBox = class(TFilterComboBox)
  private
    FKeptEntry: string;                { The text of the chosen entry while the box has no window. A text and not an index, because Filter can change in the meantime }
  protected
    procedure CreateWnd;  override;
    procedure DestroyWnd; override;
  public
    procedure Change; override;
  end;

procedure Register;



IMPLEMENTATION



procedure TLightFilterBox.Change;
begin
  inherited;
end;


procedure TLightFilterBox.CreateWnd;
VAR Kept: Integer;
begin
  inherited CreateWnd;
  Kept:= Items.IndexOf(FKeptEntry);
  if Kept >= 0
  then ItemIndex:= Kept;
end;


procedure TLightFilterBox.DestroyWnd;
begin
  if HandleAllocated AND (ItemIndex >= 0)
  then FKeptEntry:= Items[ItemIndex];
  inherited DestroyWnd;
end;


procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TLightFilterBox]);
end;


end.
