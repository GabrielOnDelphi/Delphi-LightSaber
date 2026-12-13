UNIT LightCore.AppSettings;

{=============================================================================================================
   2026.12.13
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   TAppSettings - the base class for the settings file of an application.
   It owns everything that is the same in every settings file:
     - the file path, in AppDataCore.AppDataFolder
     - the TLightStream header (signature + version)
     - the padding check at the end of the file, which catches a corrupted file
     - Load (first run: no file, so the defaults stay) and Save

   A descendant only:
     1. calls inherited Create(FileName, Signature, CurrentVersion) in its constructor, then sets its defaults
     2. overrides WriteFields (write its fields) and ReadFields (read them back, for the version found in the file)

   Example descendant: TGuiSettings in LightCore.GuiSettings.pas.
   The application creates the object and calls Load at start-up and Save at shut-down.
   The VCL demo does both in Demo\VCL\Template App 3 Full\ (uInitialization.pas, FormMain.pas).

   Changing the fields of a descendant:
     Increment CurrentVersion. ReadFields receives the version stored in the file,
     so it can read an older file and fill the new fields with their defaults.
     Never change the order of the fields of an existing version: old files would load wrong values.
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  System.SysUtils, LightCore.StreamBuff;

TYPE
  TAppSettings = class(TObject)
  protected
    FileName      : string;       // Name only, no folder. GetSettingsPath adds the folder.
    Signature     : AnsiString;   // Written into the header. A file with a different signature does not load.
    CurrentVersion: Word;         // The version that Save writes. Load refuses a file with a higher version.

    procedure WriteFields(Stream: TLightStream); virtual; abstract;
    procedure ReadFields (Stream: TLightStream; Version: Word); virtual; abstract;   // Version: the one stored in the file, 1..CurrentVersion
  public
    constructor Create(CONST aFileName: string; CONST aSignature: AnsiString; aCurrentVersion: Word);

    function  GetSettingsPath: string; virtual;     // AppDataFolder + FileName. Virtual, so a test can redirect the file.

    procedure Load;
    procedure Save;
    procedure LoadFrom(CONST FullPath: string);
    procedure SaveTo  (CONST FullPath: string);
  end;


IMPLEMENTATION

USES
   LightCore.AppData;


constructor TAppSettings.Create(CONST aFileName: string; CONST aSignature: AnsiString; aCurrentVersion: Word);
begin
  inherited Create;
  Assert(aFileName  <> '', 'TAppSettings: no file name!');
  Assert(aSignature <> '', 'TAppSettings: no signature!');
  Assert(aCurrentVersion > 0, 'TAppSettings: the version must be > 0!');

  FileName      := aFileName;
  Signature     := aSignature;
  CurrentVersion:= aCurrentVersion;
end;


function TAppSettings.GetSettingsPath: string;
begin
  Assert(AppDataCore <> NIL, 'TAppSettings.GetSettingsPath: AppDataCore is not created yet!');
  Result:= AppDataCore.AppDataFolder(TRUE) + FileName;
end;


procedure TAppSettings.Save;
begin
  SaveTo(GetSettingsPath);
end;


procedure TAppSettings.Load;
begin
  LoadFrom(GetSettingsPath);
end;


{ Raises if the file cannot be created (for example, the folder is read-only) }
procedure TAppSettings.SaveTo(CONST FullPath: string);
VAR Stream: TLightStream;
begin
  Stream:= TLightStream.CreateWrite(FullPath);
  TRY
    Stream.WriteHeader(Signature, CurrentVersion);
    WriteFields(Stream);
    Stream.WritePaddingValidation;
  FINALLY
    FreeAndNil(Stream);
  END;
end;


{ No file (first run): keeps the defaults.
  Raises if the file exists but has a wrong signature, a version this program does not know, or a damaged end (padding check). }
procedure TAppSettings.LoadFrom(CONST FullPath: string);
VAR
  Stream: TLightStream;
  FileVersion: Word;
begin
  if NOT FileExists(FullPath) then EXIT;

  Stream:= TLightStream.CreateRead(FullPath);
  TRY
    FileVersion:= Stream.ReadHeader(Signature);   // 0 = not a file of ours (logged by ReadHeader)
    if (FileVersion = 0) OR (FileVersion > CurrentVersion)
    then raise Exception.Create(ClassName + '.Load: Invalid or incompatible settings file: ' + FullPath);

    ReadFields(Stream, FileVersion);
    Stream.ReadPaddingValidation;
  FINALLY
    FreeAndNil(Stream);
  END;
end;


end.
