UNIT LightCore.GuiSettings;

{=============================================================================================================
   2026.12.13
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   TGuiSettings - an example descendant of TAppSettings (LightCore.AppSettings.pas), with two example fields (bUser, iUser).
   The VCL demo Demo\VCL\Template App 3 Full\ uses it directly, for its "User defined" settings tab.

   Do not copy this file. For settings of your own, write a small class of your own that descends from TAppSettings:
     - its constructor calls inherited Create(FileName, Signature, Version), then sets the defaults
     - WriteFields writes the fields, ReadFields reads them back
   TAppSettings does the rest: file path, header, version check, padding check, Load and Save.

   File: GUISettings.bin in AppDataFolder. Signature 'TGuiSettings', version 2.
   Layout: header, bUser (1 byte), iUser (4 bytes), padding - 91 bytes. A file of this layout loads
   (tested byte by byte in UnitTesting\Test.LightCore.AppSettings.pas).
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  System.SysUtils, LightCore.StreamBuff, LightCore.AppSettings;

TYPE
  TGuiSettings = class(TAppSettings)
  protected
    procedure WriteFields(Stream: TLightStream); override;
    procedure ReadFields (Stream: TLightStream; Version: Word); override;
  public
    { Example settings fields }
    bUser: Boolean;
    iUser: Integer;

    constructor Create;
  end;


IMPLEMENTATION


constructor TGuiSettings.Create;
begin
  inherited Create('GUISettings.bin', 'TGuiSettings', 2);
  bUser:= False;
  iUser:= 0;
end;


procedure TGuiSettings.WriteFields(Stream: TLightStream);
begin
  Stream.WriteBoolean(bUser);
  Stream.WriteInteger(iUser);
end;


{ Only version 2 is known. The layout of version 1 is not recorded anywhere, so a version 1 file is refused. }
procedure TGuiSettings.ReadFields(Stream: TLightStream; Version: Word);
begin
  if Version <> CurrentVersion
  then raise Exception.Create('TGuiSettings.Load: Unsupported settings file version: ' + IntToStr(Version));

  bUser:= Stream.ReadBoolean;
  iUser:= Stream.ReadInteger;
end;


end.
