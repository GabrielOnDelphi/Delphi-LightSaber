UNIT Test.LightCore.AppSettings;

{=============================================================================================================
   2026.12.13
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Unit tests for LightCore.AppSettings (TAppSettings) and its example descendant LightCore.GuiSettings (TGuiSettings).

   The "old file" tests write GUISettings.bin byte by byte with a TFileStream, not through TLightStream,
   so they check the file format itself: the bytes the TGuiSettings code wrote before it descended from TAppSettings.
   That layout, from LightCore.StreamBuff.pas (WriteHeader, WriteBoolean, WriteInteger, WritePaddingValidation):
     4 bytes   magic number 'LiSa'
     4 bytes   length of the signature (12), then the 12 bytes 'TGuiSettings'
     2 bytes   version (2)
     1 byte    bUser
     4 bytes   iUser
     64 bytes  the padding pattern
   Total: 91 bytes.

   Files go into <temp>\TestLcAppSettings_<GUID>\ (Test.RunFolder), deleted in TearDown.
=============================================================================================================}

INTERFACE

USES
  DUnitX.TestFramework, System.SysUtils, System.Classes, System.IOUtils;

TYPE
  [TestFixture]
  TTestAppSettings = class
  private
    FTestDir: string;
    function  testFile(CONST Name: string): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestRoundTrip;
    [Test]
    procedure TestFirstRun_NoFile_KeepsDefaults;
    [Test]
    procedure TestWrongSignature_Raises;
    [Test]
    procedure TestNewerVersion_Raises;
    [Test]
    procedure TestOlderVersion_PassedToReadFields;
    [Test]
    procedure TestOldGuiSettingsFile_Loads;
    [Test]
    procedure TestGuiSettingsSave_WritesOldBytes;
    [Test]
    procedure TestGuiSettings_Version1_Raises;
    [Test]
    procedure TestDamagedPadding_Raises;
  end;


IMPLEMENTATION

USES
  LightCore.Types, LightCore.StreamBuff, LightCore.AppSettings, LightCore.GuiSettings, Test.RunFolder;

CONST
  RunPrefix = 'TestLcAppSettings';

  { The frozen padding pattern of LightCore.StreamBuff (SafetyPaddingStr), written here as a literal because it is part of the file format }
  PaddingPattern: AnsiString = '<##LightSaber - Pattern of exactly 64 bytes for safety check.##>';


TYPE
  { TGuiSettings with its file redirected into the run folder }
  TGuiSettingsInFolder = class(TGuiSettings)
  public
    Path: string;
    function GetSettingsPath: string; override;
  end;

  { A descendant with a version chosen by the test. Version 1 has one field, version 2 adds a second. }
  TTwoVersionSettings = class(TAppSettings)
  protected
    procedure WriteFields(Stream: TLightStream); override;
    procedure ReadFields (Stream: TLightStream; Version: Word); override;
  public
    Field1: Integer;
    Field2: Integer;
    VersionRead: Word;   // The version that ReadFields received
    constructor Create(CONST aSignature: AnsiString; aVersion: Word);
  end;


function TGuiSettingsInFolder.GetSettingsPath: string;
begin
  Result:= Path;
end;


constructor TTwoVersionSettings.Create(CONST aSignature: AnsiString; aVersion: Word);
begin
  inherited Create('TwoVersion.bin', aSignature, aVersion);
  Field1:= 11;     // Defaults
  Field2:= 22;
end;


procedure TTwoVersionSettings.WriteFields(Stream: TLightStream);
begin
  Stream.WriteInteger(Field1);
  if CurrentVersion >= 2
  then Stream.WriteInteger(Field2);
end;


procedure TTwoVersionSettings.ReadFields(Stream: TLightStream; Version: Word);
begin
  VersionRead:= Version;
  Field1:= Stream.ReadInteger;
  if Version >= 2
  then Field2:= Stream.ReadInteger;   // A version 1 file has no Field2: the default stays
end;




{ Bytes of GUISettings.bin as the old TGuiSettings code wrote them (layout in the unit header) }
function OldGuiSettingsBytes(bUser: Boolean; iUser: Integer; Version: Word = 2): TBytes;
CONST
  Sig: AnsiString = 'TGuiSettings';
VAR
  Stream: TBytesStream;
  Magic, SigLen: Cardinal;
  B: Byte;
begin
  Stream:= TBytesStream.Create;
  TRY
    Magic:= $6153694C;              // 'L','i','S','a' in little-endian order
    Stream.WriteBuffer(Magic, 4);
    SigLen:= Length(Sig);
    Stream.WriteBuffer(SigLen, 4);
    Stream.WriteBuffer(Sig[1], SigLen);
    Stream.WriteBuffer(Version, 2);
    B:= Ord(bUser);
    Stream.WriteBuffer(B, 1);
    Stream.WriteBuffer(iUser, 4);
    Stream.WriteBuffer(PaddingPattern[1], Length(PaddingPattern));
    Result:= Copy(Stream.Bytes, 0, Stream.Size);
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure WriteBytesToFile(CONST FileName: string; CONST Bytes: TBytes);
VAR Stream: TFileStream;
begin
  Stream:= TFileStream.Create(FileName, fmCreate);
  TRY
    if Length(Bytes) > 0
    then Stream.WriteBuffer(Bytes[0], Length(Bytes));
  FINALLY
    FreeAndNil(Stream);
  END;
end;




procedure TTestAppSettings.Setup;
begin
  FTestDir:= NewRunFolder(RunPrefix);
end;


procedure TTestAppSettings.TearDown;
begin
  DeleteRunFolder(FTestDir, RunPrefix);
  FTestDir:= '';
end;


function TTestAppSettings.testFile(CONST Name: string): string;
begin
  Result:= TPath.Combine(FTestDir, Name);
end;




procedure TTestAppSettings.TestRoundTrip;
VAR Saved, Loaded: TGuiSettingsInFolder;
begin
  Saved:= TGuiSettingsInFolder.Create;
  TRY
    Saved.Path := testFile('GUISettings.bin');
    Saved.bUser:= TRUE;
    Saved.iUser:= -123456;
    Saved.Save;
  FINALLY
    FreeAndNil(Saved);
  END;

  Loaded:= TGuiSettingsInFolder.Create;
  TRY
    Loaded.Path:= testFile('GUISettings.bin');
    Loaded.Load;
    Assert.IsTrue (Loaded.bUser, 'bUser');
    Assert.AreEqual(-123456, Loaded.iUser, 'iUser');
  FINALLY
    FreeAndNil(Loaded);
  END;
end;


procedure TTestAppSettings.TestFirstRun_NoFile_KeepsDefaults;
VAR Settings: TTwoVersionSettings;
begin
  Settings:= TTwoVersionSettings.Create('TwoVersion', 2);
  TRY
    Settings.LoadFrom(testFile('DoesNotExist.bin'));
    Assert.AreEqual(11, Settings.Field1, 'Field1 default');
    Assert.AreEqual(22, Settings.Field2, 'Field2 default');
    Assert.AreEqual(0, Integer(Settings.VersionRead), 'ReadFields must not run');
    Assert.IsFalse(FileExists(testFile('DoesNotExist.bin')), 'Load must not create the file');
  FINALLY
    FreeAndNil(Settings);
  END;
end;


procedure TTestAppSettings.TestWrongSignature_Raises;
VAR
  Other: TTwoVersionSettings;
  Gui: TGuiSettingsInFolder;
begin
  Other:= TTwoVersionSettings.Create('SomeOtherApp', 2);
  TRY
    Other.SaveTo(testFile('GUISettings.bin'));
  FINALLY
    FreeAndNil(Other);
  END;

  Gui:= TGuiSettingsInFolder.Create;
  TRY
    Gui.Path:= testFile('GUISettings.bin');
    Assert.WillRaise(procedure begin Gui.Load; end, Exception, 'A file with another signature must not load');
    Assert.IsFalse(Gui.bUser, 'bUser keeps its default');
    Assert.AreEqual(0, Gui.iUser, 'iUser keeps its default');
  FINALLY
    FreeAndNil(Gui);
  END;
end;


procedure TTestAppSettings.TestNewerVersion_Raises;
VAR Gui: TGuiSettingsInFolder;
begin
  WriteBytesToFile(testFile('GUISettings.bin'), OldGuiSettingsBytes(TRUE, 5, 3));   // Version 3: written by a newer program

  Gui:= TGuiSettingsInFolder.Create;
  TRY
    Gui.Path:= testFile('GUISettings.bin');
    Assert.WillRaise(procedure begin Gui.Load; end, Exception, 'A file of a newer version must not load');
  FINALLY
    FreeAndNil(Gui);
  END;
end;


procedure TTestAppSettings.TestOlderVersion_PassedToReadFields;
VAR V1, V2: TTwoVersionSettings;
begin
  V1:= TTwoVersionSettings.Create('TwoVersion', 1);
  TRY
    V1.Field1:= 1000;
    V1.Field2:= 2000;   // Not written: version 1 has no Field2
    V1.SaveTo(testFile('TwoVersion.bin'));
  FINALLY
    FreeAndNil(V1);
  END;

  V2:= TTwoVersionSettings.Create('TwoVersion', 2);
  TRY
    V2.LoadFrom(testFile('TwoVersion.bin'));
    Assert.AreEqual(1, Integer(V2.VersionRead), 'ReadFields must receive the version of the file');
    Assert.AreEqual(1000, V2.Field1, 'Field1 from the file');
    Assert.AreEqual(22,   V2.Field2, 'Field2 keeps its default');
  FINALLY
    FreeAndNil(V2);
  END;
end;


procedure TTestAppSettings.TestOldGuiSettingsFile_Loads;
VAR Gui: TGuiSettingsInFolder;
begin
  WriteBytesToFile(testFile('GUISettings.bin'), OldGuiSettingsBytes(TRUE, $12345678));

  Gui:= TGuiSettingsInFolder.Create;
  TRY
    Gui.Path:= testFile('GUISettings.bin');
    Gui.Load;
    Assert.IsTrue(Gui.bUser, 'bUser');
    Assert.AreEqual($12345678, Gui.iUser, 'iUser');
  FINALLY
    FreeAndNil(Gui);
  END;
end;


procedure TTestAppSettings.TestGuiSettingsSave_WritesOldBytes;
VAR
  Gui: TGuiSettingsInFolder;
  Expected, Actual: TBytes;
  i: Integer;
begin
  Gui:= TGuiSettingsInFolder.Create;
  TRY
    Gui.Path := testFile('GUISettings.bin');
    Gui.bUser:= TRUE;
    Gui.iUser:= $12345678;
    Gui.Save;
  FINALLY
    FreeAndNil(Gui);
  END;

  Expected:= OldGuiSettingsBytes(TRUE, $12345678);
  Actual  := TFile.ReadAllBytes(testFile('GUISettings.bin'));

  Assert.AreEqual(91, Integer(Length(Expected)), 'Size of the old format');
  Assert.AreEqual(Integer(Length(Expected)), Integer(Length(Actual)), 'File size');
  for i:= 0 to High(Expected) do
    Assert.AreEqual(Expected[i], Actual[i], 'Byte ' + IntToStr(i));
end;


procedure TTestAppSettings.TestGuiSettings_Version1_Raises;
VAR Gui: TGuiSettingsInFolder;
begin
  WriteBytesToFile(testFile('GUISettings.bin'), OldGuiSettingsBytes(TRUE, 5, 1));

  Gui:= TGuiSettingsInFolder.Create;
  TRY
    Gui.Path:= testFile('GUISettings.bin');
    Assert.WillRaise(procedure begin Gui.Load; end, Exception, 'The old code refused version 1; the new code must too');
  FINALLY
    FreeAndNil(Gui);
  END;
end;


procedure TTestAppSettings.TestDamagedPadding_Raises;
VAR
  Bytes: TBytes;
  Gui: TGuiSettingsInFolder;
begin
  Bytes:= OldGuiSettingsBytes(TRUE, 5);
  Bytes[High(Bytes) - 10]:= Ord('X');     // Damage one byte of the padding pattern
  WriteBytesToFile(testFile('GUISettings.bin'), Bytes);

  Gui:= TGuiSettingsInFolder.Create;
  TRY
    Gui.Path:= testFile('GUISettings.bin');
    Assert.WillRaise(procedure begin Gui.Load; end, EStreamDataError, 'A damaged padding must raise');
  FINALLY
    FreeAndNil(Gui);
  END;
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestAppSettings);
end.
