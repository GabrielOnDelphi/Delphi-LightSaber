unit Test.LightCore.IOPlatformFile;

{=============================================================================================================
   Unit tests for LightCore.IOPlatformFile.pas
   Tests line ending detection and conversion between Windows, Unix, and Mac formats.

   Requires: TESTINSIGHT compiler directive for TestInsight integration
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  LightCore.IOPlatformFile;

type
  [TestFixture]
  TTestIOPlatformFile = class
  private
    FTestDir: string;
    procedure CleanupTestDir;
    function CreateTestStream(const Content: TBytes): TMemoryStream;
    function StreamToBytes(Stream: TStream): TBytes;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { GetEnterType Tests }
    [Test]
    procedure TestGetEnterType_Windows;

    [Test]
    procedure TestGetEnterType_Unix;

    [Test]
    procedure TestGetEnterType_Mac;

    [Test]
    procedure TestGetEnterType_Unknown;

    [Test]
    procedure TestGetEnterType_EmptyStream;

    [Test]
    procedure TestGetEnterType_CRAtEndOfFile;

    { GetEnterTypeS Tests }
    [Test]
    procedure TestGetEnterTypeS_Windows;

    [Test]
    procedure TestGetEnterTypeS_Unix;

    [Test]
    procedure TestGetEnterTypeS_FileNotFound;

    { IsMacFile Tests }
    [Test]
    procedure TestIsMacFile_True;

    [Test]
    procedure TestIsMacFile_False_Windows;

    [Test]
    procedure TestIsMacFile_False_Unix;

    { WinToUnix Tests }
    [Test]
    procedure TestWinToUnix_Basic;

    [Test]
    procedure TestWinToUnix_MultipleLines;

    [Test]
    procedure TestWinToUnix_NoLineEndings;

    [Test]
    procedure TestWinToUnix_WithNotify;

    { UnixToWin Tests }
    [Test]
    procedure TestUnixToWin_Basic;

    [Test]
    procedure TestUnixToWin_MultipleLines;

    [Test]
    procedure TestUnixToWin_NoLineEndings;

    { MacToWin Tests }
    [Test]
    procedure TestMacToWin_Basic;

    [Test]
    procedure TestMacToWin_MultipleLines;

    { Mixed-file Tests - a file that holds BOTH kinds of line ending inside it }
    [Test]
    procedure TestUnixToWin_Mixed_NoDoubleCR;

    [Test]
    procedure TestMacToWin_Mixed_NoDoubleLF;

    [Test]
    procedure TestMacToWin_CRAtEndOfFile;

    { AnyToWin Tests }
    [Test]
    procedure TestAnyToWin_AllThreeKinds;

    [Test]
    procedure TestAnyToWin_File;

    [Test]
    procedure TestAnyToWin_AlreadyWindows_Unchanged;

    [Test]
    procedure TestAnyToWin_CRAtEndOfFile;

    { FixEntersInPlace Tests }
    [Test]
    procedure TestFixEntersInPlace_Converts;

    [Test]
    procedure TestFixEntersInPlace_LeavesCorrectFileAlone;

    [Test]
    procedure TestFixEntersInPlace_Utf16_RaisesKeepsFile;

    { Round-trip Tests }
    [Test]
    procedure TestRoundTrip_WinToUnixToWin;

    [Test]
    procedure TestRoundTrip_UnixToWinToUnix;

    { File-based Tests }
    [Test]
    procedure TestWinToUnix_File;

    [Test]
    procedure TestUnixToWin_File;

    [Test]
    procedure TestMacToWin_File;

    [Test]
    procedure TestMacToWin_File_NotMac;

    { An operating-system read that fails in the middle of the file (Read returns 0 before Size).
      Every routine must raise EReadError instead of looping on the same position. }
    [Test]
    procedure TestReadFails_GetEnterType_Raises;

    [Test]
    procedure TestReadFails_GetEnterType_AfterCR_Raises;

    [Test]
    procedure TestReadFails_IsMacFile_Raises;

    [Test]
    procedure TestReadFails_UnixToWin_Raises;

    [Test]
    procedure TestReadFails_WinToUnix_Raises;

    [Test]
    procedure TestReadFails_MacToWin_Raises;

    [Test]
    procedure TestReadFails_AnyToWin_Raises;

    { An output stream that takes no byte and raises nothing, as a TFileStream on a full disk does }
    [Test]
    procedure TestWriteFails_AllConverters_Raise;

    [Test]
    procedure TestFileConverters_Utf16_RaiseWriteNothing;
  end;

implementation

USES
  Test.RunFolder;

CONST
  RunPrefix = 'TestLcIOPlatformFile';


TYPE
  { Raised by TStuckStream when the code under test keeps calling Read after Read returned 0.
    Stops an endless loop, so a red run fails on its assertion instead of hanging. }
  ESpinGuard = class(Exception);

  { A memory stream whose Read returns 0 from position FailAt on, while Size stays larger:
    the shape of a read that fails in the middle of a file. }
  TStuckStream = class(TMemoryStream)
  private
    FFailAt: Int64;
    FZeroReads: Integer;
  public
    constructor Create(CONST Content: AnsiString; FailAt: Int64);
    function Read(var Buffer; Count: Longint): Longint; override;
  end;

constructor TStuckStream.Create(CONST Content: AnsiString; FailAt: Int64);
begin
  inherited Create;
  if Length(Content) > 0
  then WriteBuffer(Content[1], Length(Content));
  Position:= 0;
  FFailAt:= FailAt;
end;

function TStuckStream.Read(var Buffer; Count: Longint): Longint;
begin
  if Position < FFailAt then
   begin
     if Position + Count > FFailAt
     then Count:= Longint(FFailAt - Position);   { a read never crosses the failure point }
     EXIT(inherited Read(Buffer, Count));
   end;

  Inc(FZeroReads);
  if FZeroReads > 1000
  then raise ESpinGuard.Create('Read was called 1000 times after it returned 0');
  Result:= 0;
end;


TYPE
  { Write answers 0 bytes written from call number FFailAt on (1 = the first call) }
  TFullStream = class(TMemoryStream)
  private
    FFailAt: Integer;
    FWrites: Integer;
  public
    constructor Create(FailAt: Integer);
    function Write(const Buffer; Count: Longint): Longint; override;
  end;

constructor TFullStream.Create(FailAt: Integer);
begin
  inherited Create;
  FFailAt:= FailAt;
end;

function TFullStream.Write(const Buffer; Count: Longint): Longint;
begin
  Inc(FWrites);
  if FWrites >= FFailAt
  then Result:= 0
  else Result:= inherited Write(Buffer, Count);
end;


procedure TTestIOPlatformFile.Setup;
begin
  FTestDir:= NewRunFolder(RunPrefix);
end;


procedure TTestIOPlatformFile.TearDown;
begin
  CleanupTestDir;
end;


procedure TTestIOPlatformFile.CleanupTestDir;
begin
  DeleteRunFolder(FTestDir, RunPrefix);
  FTestDir:= '';
end;


function TTestIOPlatformFile.CreateTestStream(const Content: TBytes): TMemoryStream;
begin
  Result:= TMemoryStream.Create;
  if Length(Content) > 0
  then Result.WriteBuffer(Content[0], Length(Content));
  Result.Position:= 0;
end;


function TTestIOPlatformFile.StreamToBytes(Stream: TStream): TBytes;
begin
  Stream.Position:= 0;
  SetLength(Result, Stream.Size);
  if Stream.Size > 0
  then Stream.ReadBuffer(Result[0], Stream.Size);
end;


{ GetEnterType Tests }

procedure TTestIOPlatformFile.TestGetEnterType_Windows;
VAR
  Stream: TMemoryStream;
  EnterT: TEnterType;
begin
  { Windows: CR LF ($0D $0A) }
  Stream:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42));  { A<CRLF>B }
  TRY
    EnterT:= GetEnterType(Stream);
    Assert.AreEqual(etWin, EnterT);
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestIOPlatformFile.TestGetEnterType_Unix;
VAR
  Stream: TMemoryStream;
  EnterT: TEnterType;
begin
  { Unix: LF only ($0A) }
  Stream:= CreateTestStream(TBytes.Create($41, $0A, $42));  { A<LF>B }
  TRY
    EnterT:= GetEnterType(Stream);
    Assert.AreEqual(etNix, EnterT);
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestIOPlatformFile.TestGetEnterType_Mac;
VAR
  Stream: TMemoryStream;
  EnterT: TEnterType;
begin
  { Mac: CR only ($0D) not followed by LF }
  Stream:= CreateTestStream(TBytes.Create($41, $0D, $42));  { A<CR>B }
  TRY
    EnterT:= GetEnterType(Stream);
    Assert.AreEqual(etMac, EnterT);
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestIOPlatformFile.TestGetEnterType_Unknown;
VAR
  Stream: TMemoryStream;
  EnterT: TEnterType;
begin
  { No line endings }
  Stream:= CreateTestStream(TBytes.Create($41, $42, $43));  { ABC }
  TRY
    EnterT:= GetEnterType(Stream);
    Assert.AreEqual(etUnknown, EnterT);
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestIOPlatformFile.TestGetEnterType_EmptyStream;
VAR
  Stream: TMemoryStream;
  EnterT: TEnterType;
begin
  Stream:= CreateTestStream(TBytes.Create());
  TRY
    EnterT:= GetEnterType(Stream);
    Assert.AreEqual(etUnknown, EnterT);
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestIOPlatformFile.TestGetEnterType_CRAtEndOfFile;
VAR
  Stream: TMemoryStream;
  EnterT: TEnterType;
begin
  { CR at end of file (edge case) }
  Stream:= CreateTestStream(TBytes.Create($41, $42, $0D));  { AB<CR> }
  TRY
    EnterT:= GetEnterType(Stream);
    Assert.AreEqual(etMac, EnterT);
  FINALLY
    FreeAndNil(Stream);
  END;
end;


{ GetEnterTypeS Tests }

procedure TTestIOPlatformFile.TestGetEnterTypeS_Windows;
VAR
  FilePath, Result: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'win.txt');
  TFile.WriteAllBytes(FilePath, TBytes.Create($41, $0D, $0A, $42));

  Result:= GetEnterTypeS(FilePath);
  Assert.AreEqual('Win', Result);
end;


procedure TTestIOPlatformFile.TestGetEnterTypeS_Unix;
VAR
  FilePath, Result: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'unix.txt');
  TFile.WriteAllBytes(FilePath, TBytes.Create($41, $0A, $42));

  Result:= GetEnterTypeS(FilePath);
  Assert.AreEqual('Nix', Result);
end;


procedure TTestIOPlatformFile.TestGetEnterTypeS_FileNotFound;
begin
  Assert.WillRaise(
    procedure
    begin
      GetEnterTypeS(TPath.Combine(FTestDir, 'nonexistent.txt'));
    end,
    Exception
  );
end;


{ IsMacFile Tests }

procedure TTestIOPlatformFile.TestIsMacFile_True;
VAR
  Stream: TMemoryStream;
begin
  Stream:= CreateTestStream(TBytes.Create($41, $0D, $42, $0D, $43));  { A<CR>B<CR>C }
  TRY
    Assert.IsTrue(IsMacFile(Stream));
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestIOPlatformFile.TestIsMacFile_False_Windows;
VAR
  Stream: TMemoryStream;
begin
  Stream:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42));  { A<CRLF>B }
  TRY
    Assert.IsFalse(IsMacFile(Stream));
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure TTestIOPlatformFile.TestIsMacFile_False_Unix;
VAR
  Stream: TMemoryStream;
begin
  Stream:= CreateTestStream(TBytes.Create($41, $0A, $42));  { A<LF>B }
  TRY
    Assert.IsFalse(IsMacFile(Stream));
  FINALLY
    FreeAndNil(Stream);
  END;
end;


{ WinToUnix Tests }

procedure TTestIOPlatformFile.TestWinToUnix_Basic;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  { Input: A<CRLF>B -> Output: A<LF>B }
  InStream:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42));
  OutStream:= TMemoryStream.Create;
  TRY
    WinToUnix(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(3, Integer(Length(ResultBytes)));
    Assert.AreEqual(Byte($41), ResultBytes[0]);  { A }
    Assert.AreEqual(Byte($0A), ResultBytes[1]);  { LF }
    Assert.AreEqual(Byte($42), ResultBytes[2]);  { B }
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


procedure TTestIOPlatformFile.TestWinToUnix_MultipleLines;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  { Input: A<CRLF>B<CRLF>C -> Output: A<LF>B<LF>C }
  InStream:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42, $0D, $0A, $43));
  OutStream:= TMemoryStream.Create;
  TRY
    WinToUnix(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(5, Integer(Length(ResultBytes)));  { 3 chars + 2 LF }
    Assert.AreEqual(Byte($41), ResultBytes[0]);  { A }
    Assert.AreEqual(Byte($0A), ResultBytes[1]);  { LF }
    Assert.AreEqual(Byte($42), ResultBytes[2]);  { B }
    Assert.AreEqual(Byte($0A), ResultBytes[3]);  { LF }
    Assert.AreEqual(Byte($43), ResultBytes[4]);  { C }
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


procedure TTestIOPlatformFile.TestWinToUnix_NoLineEndings;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  InStream:= CreateTestStream(TBytes.Create($41, $42, $43));  { ABC }
  OutStream:= TMemoryStream.Create;
  TRY
    WinToUnix(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(3, Integer(Length(ResultBytes)));
    Assert.AreEqual(Byte($41), ResultBytes[0]);
    Assert.AreEqual(Byte($42), ResultBytes[1]);
    Assert.AreEqual(Byte($43), ResultBytes[2]);
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


procedure TTestIOPlatformFile.TestWinToUnix_WithNotify;
VAR
  InStream, OutStream: TMemoryStream;
  NotifyCount: Integer;
begin
  NotifyCount:= 0;
  InStream:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42));
  OutStream:= TMemoryStream.Create;
  TRY
    WinToUnix(InStream, OutStream,
      procedure(Kind: TConvertNotifyKind; Value: LongInt)
      begin
        Inc(NotifyCount);
      end
    );

    { Should have been called: 1 for nkMax + 4 for each byte + 1 for completion }
    Assert.IsTrue(NotifyCount > 0, 'Notify should have been called');
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


{ UnixToWin Tests }

procedure TTestIOPlatformFile.TestUnixToWin_Basic;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  { Input: A<LF>B -> Output: A<CRLF>B }
  InStream:= CreateTestStream(TBytes.Create($41, $0A, $42));
  OutStream:= TMemoryStream.Create;
  TRY
    UnixToWin(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(4, Integer(Length(ResultBytes)));
    Assert.AreEqual(Byte($41), ResultBytes[0]);  { A }
    Assert.AreEqual(Byte($0D), ResultBytes[1]);  { CR }
    Assert.AreEqual(Byte($0A), ResultBytes[2]);  { LF }
    Assert.AreEqual(Byte($42), ResultBytes[3]);  { B }
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


procedure TTestIOPlatformFile.TestUnixToWin_MultipleLines;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  { Input: A<LF>B<LF>C -> Output: A<CRLF>B<CRLF>C }
  InStream:= CreateTestStream(TBytes.Create($41, $0A, $42, $0A, $43));
  OutStream:= TMemoryStream.Create;
  TRY
    UnixToWin(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(7, Integer(Length(ResultBytes)));  { 3 chars + 2*CRLF }
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


procedure TTestIOPlatformFile.TestUnixToWin_NoLineEndings;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  InStream:= CreateTestStream(TBytes.Create($41, $42, $43));
  OutStream:= TMemoryStream.Create;
  TRY
    UnixToWin(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(3, Integer(Length(ResultBytes)));
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


{ MacToWin Tests }

procedure TTestIOPlatformFile.TestMacToWin_Basic;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  { Input: A<CR>B -> Output: A<CRLF>B }
  InStream:= CreateTestStream(TBytes.Create($41, $0D, $42));
  OutStream:= TMemoryStream.Create;
  TRY
    MacToWin(InStream, OutStream);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(4, Integer(Length(ResultBytes)));
    Assert.AreEqual(Byte($41), ResultBytes[0]);  { A }
    Assert.AreEqual(Byte($0D), ResultBytes[1]);  { CR }
    Assert.AreEqual(Byte($0A), ResultBytes[2]);  { LF }
    Assert.AreEqual(Byte($42), ResultBytes[3]);  { B }
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


procedure TTestIOPlatformFile.TestMacToWin_MultipleLines;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  InStream:= CreateTestStream(TBytes.Create($41, $0D, $42, $0D, $43));
  OutStream:= TMemoryStream.Create;
  TRY
    MacToWin(InStream, OutStream);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(7, Integer(Length(ResultBytes)));  { 3 chars + 2*CRLF }
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


{ Round-trip Tests }

procedure TTestIOPlatformFile.TestRoundTrip_WinToUnixToWin;
VAR
  Original, Step1, Step2: TMemoryStream;
  OrigBytes, FinalBytes: TBytes;
begin
  { Windows -> Unix -> Windows should preserve content }
  Original:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42, $0D, $0A, $43));
  Step1:= TMemoryStream.Create;
  Step2:= TMemoryStream.Create;
  TRY
    OrigBytes:= StreamToBytes(Original);
    Original.Position:= 0;

    WinToUnix(Original, Step1, nil);
    Step1.Position:= 0;

    UnixToWin(Step1, Step2, nil);
    FinalBytes:= StreamToBytes(Step2);

    Assert.AreEqual(Integer(Length(OrigBytes)), Integer(Length(FinalBytes)), 'Round-trip should preserve size');
    Assert.IsTrue(CompareMem(@OrigBytes[0], @FinalBytes[0], Length(OrigBytes)),
      'Round-trip should preserve content');
  FINALLY
    FreeAndNil(Original);
    FreeAndNil(Step1);
    FreeAndNil(Step2);
  END;
end;


procedure TTestIOPlatformFile.TestRoundTrip_UnixToWinToUnix;
VAR
  Original, Step1, Step2: TMemoryStream;
  OrigBytes, FinalBytes: TBytes;
begin
  { Unix -> Windows -> Unix should preserve content }
  Original:= CreateTestStream(TBytes.Create($41, $0A, $42, $0A, $43));
  Step1:= TMemoryStream.Create;
  Step2:= TMemoryStream.Create;
  TRY
    OrigBytes:= StreamToBytes(Original);
    Original.Position:= 0;

    UnixToWin(Original, Step1, nil);
    Step1.Position:= 0;

    WinToUnix(Step1, Step2, nil);
    FinalBytes:= StreamToBytes(Step2);

    Assert.AreEqual(Integer(Length(OrigBytes)), Integer(Length(FinalBytes)), 'Round-trip should preserve size');
    Assert.IsTrue(CompareMem(@OrigBytes[0], @FinalBytes[0], Length(OrigBytes)),
      'Round-trip should preserve content');
  FINALLY
    FreeAndNil(Original);
    FreeAndNil(Step1);
    FreeAndNil(Step2);
  END;
end;


{ File-based Tests }

procedure TTestIOPlatformFile.TestWinToUnix_File;
VAR
  InPath, OutPath: string;
  ResultBytes: TBytes;
begin
  InPath:= TPath.Combine(FTestDir, 'win_input.txt');
  OutPath:= TPath.Combine(FTestDir, 'unix_output.txt');

  TFile.WriteAllBytes(InPath, TBytes.Create($41, $0D, $0A, $42));
  WinToUnix(InPath, OutPath, nil);

  Assert.IsTrue(FileExists(OutPath), 'Output file should exist');
  ResultBytes:= TFile.ReadAllBytes(OutPath);
  Assert.AreEqual(3, Integer(Length(ResultBytes)));
  Assert.AreEqual(Byte($0A), ResultBytes[1]);  { LF, no CR }
end;


procedure TTestIOPlatformFile.TestUnixToWin_File;
VAR
  InPath, OutPath: string;
  ResultBytes: TBytes;
begin
  InPath:= TPath.Combine(FTestDir, 'unix_input.txt');
  OutPath:= TPath.Combine(FTestDir, 'win_output.txt');

  TFile.WriteAllBytes(InPath, TBytes.Create($41, $0A, $42));
  UnixToWin(InPath, OutPath, nil);

  Assert.IsTrue(FileExists(OutPath), 'Output file should exist');
  ResultBytes:= TFile.ReadAllBytes(OutPath);
  Assert.AreEqual(4, Integer(Length(ResultBytes)));
  Assert.AreEqual(Byte($0D), ResultBytes[1]);  { CR }
  Assert.AreEqual(Byte($0A), ResultBytes[2]);  { LF }
end;


procedure TTestIOPlatformFile.TestMacToWin_File;
VAR
  InPath, OutPath: string;
  WasConverted: Boolean;
  ResultBytes: TBytes;
begin
  InPath:= TPath.Combine(FTestDir, 'mac_input.txt');
  OutPath:= TPath.Combine(FTestDir, 'win_output.txt');

  TFile.WriteAllBytes(InPath, TBytes.Create($41, $0D, $42));  { Mac format }
  WasConverted:= MacToWin(InPath, OutPath);

  Assert.IsTrue(WasConverted, 'Should return True for Mac file');
  Assert.IsTrue(FileExists(OutPath), 'Output file should exist');
  ResultBytes:= TFile.ReadAllBytes(OutPath);
  Assert.AreEqual(4, Integer(Length(ResultBytes)));
end;


procedure TTestIOPlatformFile.TestMacToWin_File_NotMac;
VAR
  InPath, OutPath: string;
  WasConverted: Boolean;
begin
  InPath:= TPath.Combine(FTestDir, 'win_input.txt');
  OutPath:= TPath.Combine(FTestDir, 'output.txt');

  TFile.WriteAllBytes(InPath, TBytes.Create($41, $0D, $0A, $42));  { Windows format }
  WasConverted:= MacToWin(InPath, OutPath);

  Assert.IsFalse(WasConverted, 'Should return False for non-Mac file');
  Assert.IsFalse(FileExists(OutPath), 'Output file should NOT exist when not converted');
end;


{ Mixed-file Tests }

{ A file where SOME lines already end in CRLF and some end in a solitary LF.
  The old code wrote a CR in front of every LF, so the already-correct lines came out as CR CR LF. }
procedure TTestIOPlatformFile.TestUnixToWin_Mixed_NoDoubleCR;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
  i: Integer;
begin
  { Input: A<CRLF>B<LF>C  ->  Output: A<CRLF>B<CRLF>C }
  InStream:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42, $0A, $43));
  OutStream:= TMemoryStream.Create;
  TRY
    UnixToWin(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(7, Integer(Length(ResultBytes)), 'One CR must be added, not two');
    Assert.AreEqual(Byte($41), ResultBytes[0]);  { A }
    Assert.AreEqual(Byte($0D), ResultBytes[1]);  { CR }
    Assert.AreEqual(Byte($0A), ResultBytes[2]);  { LF }
    Assert.AreEqual(Byte($42), ResultBytes[3]);  { B }
    Assert.AreEqual(Byte($0D), ResultBytes[4]);  { CR }
    Assert.AreEqual(Byte($0A), ResultBytes[5]);  { LF }
    Assert.AreEqual(Byte($43), ResultBytes[6]);  { C }

    for i:= 1 to High(ResultBytes) DO
      Assert.IsFalse((ResultBytes[i] = $0D) AND (ResultBytes[i-1] = $0D), 'Doubled CR at byte '+ IntToStr(i));
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


{ The mirror case: SOME lines already end in CRLF and some end in a solitary CR.
  The old code wrote a LF after every CR, so the already-correct lines came out as CR LF LF. }
procedure TTestIOPlatformFile.TestMacToWin_Mixed_NoDoubleLF;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
  i: Integer;
begin
  { Input: A<CRLF>B<CR>C  ->  Output: A<CRLF>B<CRLF>C }
  InStream:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42, $0D, $43));
  OutStream:= TMemoryStream.Create;
  TRY
    MacToWin(InStream, OutStream);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(7, Integer(Length(ResultBytes)), 'One LF must be added, not two');
    Assert.AreEqual(Byte($41), ResultBytes[0]);  { A }
    Assert.AreEqual(Byte($0D), ResultBytes[1]);  { CR }
    Assert.AreEqual(Byte($0A), ResultBytes[2]);  { LF }
    Assert.AreEqual(Byte($42), ResultBytes[3]);  { B }
    Assert.AreEqual(Byte($0D), ResultBytes[4]);  { CR }
    Assert.AreEqual(Byte($0A), ResultBytes[5]);  { LF }
    Assert.AreEqual(Byte($43), ResultBytes[6]);  { C }

    for i:= 1 to High(ResultBytes) DO
      Assert.IsFalse((ResultBytes[i] = $0A) AND (ResultBytes[i-1] = $0A), 'Doubled LF at byte '+ IntToStr(i));
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


{ A CR as the very last byte has no byte after it to decide on. It must still come out as CRLF. }
procedure TTestIOPlatformFile.TestMacToWin_CRAtEndOfFile;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  { Input: A<CR>  ->  Output: A<CRLF> }
  InStream:= CreateTestStream(TBytes.Create($41, $0D));
  OutStream:= TMemoryStream.Create;
  TRY
    MacToWin(InStream, OutStream);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(3, Integer(Length(ResultBytes)), 'A trailing CR must not be dropped');
    Assert.AreEqual(Byte($41), ResultBytes[0]);  { A }
    Assert.AreEqual(Byte($0D), ResultBytes[1]);  { CR }
    Assert.AreEqual(Byte($0A), ResultBytes[2]);  { LF }
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


{ AnyToWin Tests }

procedure TTestIOPlatformFile.TestAnyToWin_File;
VAR InPath, OutPath: string;
begin
  InPath := TPath.Combine(FTestDir, 'any_input.txt');
  OutPath:= TPath.Combine(FTestDir, 'any_output.txt');
  TFile.WriteAllBytes(InPath, TBytes.Create($41, $0A, $42, $0D, $43, $0D, $0A, $44));
  AnyToWin(InPath, OutPath, nil);
  Assert.AreEqual('A'#13#10'B'#13#10'C'#13#10'D', TFile.ReadAllText(OutPath));
end;


procedure TTestIOPlatformFile.TestAnyToWin_AllThreeKinds;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
  i: Integer;
begin
  { Input: A<LF>B<CR>C<CRLF>D  ->  Output: A<CRLF>B<CRLF>C<CRLF>D }
  InStream:= CreateTestStream(TBytes.Create($41, $0A, $42, $0D, $43, $0D, $0A, $44));
  OutStream:= TMemoryStream.Create;
  TRY
    AnyToWin(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(10, Integer(Length(ResultBytes)), '4 chars + 3 CRLF pairs');
    Assert.AreEqual(Byte($41), ResultBytes[0]);  { A }
    Assert.AreEqual(Byte($0D), ResultBytes[1]);
    Assert.AreEqual(Byte($0A), ResultBytes[2]);
    Assert.AreEqual(Byte($42), ResultBytes[3]);  { B }
    Assert.AreEqual(Byte($0D), ResultBytes[4]);
    Assert.AreEqual(Byte($0A), ResultBytes[5]);
    Assert.AreEqual(Byte($43), ResultBytes[6]);  { C }
    Assert.AreEqual(Byte($0D), ResultBytes[7]);
    Assert.AreEqual(Byte($0A), ResultBytes[8]);
    Assert.AreEqual(Byte($44), ResultBytes[9]);  { D }

    for i:= 1 to High(ResultBytes) DO
     begin
      Assert.IsFalse((ResultBytes[i] = $0D) AND (ResultBytes[i-1] = $0D), 'Doubled CR at byte '+ IntToStr(i));
      Assert.IsFalse((ResultBytes[i] = $0A) AND (ResultBytes[i-1] = $0A), 'Doubled LF at byte '+ IntToStr(i));
     end;
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


procedure TTestIOPlatformFile.TestAnyToWin_AlreadyWindows_Unchanged;
VAR
  InStream, OutStream: TMemoryStream;
  OrigBytes, ResultBytes: TBytes;
begin
  InStream:= CreateTestStream(TBytes.Create($41, $0D, $0A, $42, $0D, $0A, $43));
  OutStream:= TMemoryStream.Create;
  TRY
    OrigBytes:= StreamToBytes(InStream);
    InStream.Position:= 0;

    AnyToWin(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(Integer(Length(OrigBytes)), Integer(Length(ResultBytes)), 'A correct file must come out byte for byte the same');
    Assert.IsTrue(CompareMem(@OrigBytes[0], @ResultBytes[0], Length(OrigBytes)), 'Content changed');
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


procedure TTestIOPlatformFile.TestAnyToWin_CRAtEndOfFile;
VAR
  InStream, OutStream: TMemoryStream;
  ResultBytes: TBytes;
begin
  { Input: A<CR>  ->  Output: A<CRLF> }
  InStream:= CreateTestStream(TBytes.Create($41, $0D));
  OutStream:= TMemoryStream.Create;
  TRY
    AnyToWin(InStream, OutStream, nil);
    ResultBytes:= StreamToBytes(OutStream);

    Assert.AreEqual(3, Integer(Length(ResultBytes)), 'A trailing CR must not be dropped');
    Assert.AreEqual(Byte($0D), ResultBytes[1]);
    Assert.AreEqual(Byte($0A), ResultBytes[2]);
  FINALLY
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  END;
end;


{ FixEntersInPlace Tests }

procedure TTestIOPlatformFile.TestFixEntersInPlace_Converts;
VAR
  FilePath: string;
  Changed: Boolean;
  ResultBytes: TBytes;
begin
  FilePath:= TPath.Combine(FTestDir, 'mixed.txt');
  TFile.WriteAllBytes(FilePath, TBytes.Create($41, $0D, $0A, $42, $0A, $43));  { A<CRLF>B<LF>C }

  Changed:= FixEntersInPlace(FilePath);

  Assert.IsTrue(Changed, 'The file held a solitary LF, so it had to be changed');
  ResultBytes:= TFile.ReadAllBytes(FilePath);
  Assert.AreEqual(7, Integer(Length(ResultBytes)));
  Assert.AreEqual(Byte($0D), ResultBytes[4]);
  Assert.AreEqual(Byte($0A), ResultBytes[5]);
end;


procedure TTestIOPlatformFile.TestFixEntersInPlace_LeavesCorrectFileAlone;
VAR
  FilePath: string;
  Changed: Boolean;
  ResultBytes: TBytes;
begin
  FilePath:= TPath.Combine(FTestDir, 'already_win.txt');
  TFile.WriteAllBytes(FilePath, TBytes.Create($41, $0D, $0A, $42));  { A<CRLF>B }

  Changed:= FixEntersInPlace(FilePath);

  Assert.IsFalse(Changed, 'A file that is already CRLF must not be rewritten');
  ResultBytes:= TFile.ReadAllBytes(FilePath);
  Assert.AreEqual(4, Integer(Length(ResultBytes)));
  Assert.AreEqual(Byte($0D), ResultBytes[1]);
  Assert.AreEqual(Byte($0A), ResultBytes[2]);
end;


{ A<CRLF>B in UTF-16, little endian and big endian. The byte-level conversion would write extra bytes into both }
procedure TTestIOPlatformFile.TestFixEntersInPlace_Utf16_RaisesKeepsFile;
VAR FilePath: string;
begin
  FilePath:= TPath.Combine(FTestDir, 'utf16.txt');

  TFile.WriteAllBytes(FilePath, TBytes.Create($FF, $FE, $41, $00, $0D, $00, $0A, $00, $42, $00));
  Assert.WillRaise(procedure begin FixEntersInPlace(FilePath); end, Exception);
  Assert.AreEqual(Int64(10), TFile.GetSize(FilePath), 'Little endian: the file must not be changed');

  TFile.WriteAllBytes(FilePath, TBytes.Create($FE, $FF, $00, $41, $00, $0D, $00, $0A, $00, $42));
  Assert.WillRaise(procedure begin FixEntersInPlace(FilePath); end, Exception);
  Assert.AreEqual(Int64(10), TFile.GetSize(FilePath), 'Big endian: the file must not be changed');
end;


{ Read fails in the middle of the file }

procedure TTestIOPlatformFile.TestReadFails_GetEnterType_Raises;
var InStream: TStuckStream;
begin
  InStream:= TStuckStream.Create('abcdef', 2);
  try
    Assert.WillRaise(procedure begin GetEnterType(InStream); end, EReadError);
  finally
    FreeAndNil(InStream);
  end;
end;


{ The read of the byte after a CR fails: the old code compared an unread byte with LF. }
procedure TTestIOPlatformFile.TestReadFails_GetEnterType_AfterCR_Raises;
var InStream: TStuckStream;
begin
  InStream:= TStuckStream.Create('ab'#13'cd', 3);
  try
    Assert.WillRaise(procedure begin GetEnterType(InStream); end, EReadError);
  finally
    FreeAndNil(InStream);
  end;
end;


procedure TTestIOPlatformFile.TestReadFails_IsMacFile_Raises;
var InStream: TStuckStream;
begin
  InStream:= TStuckStream.Create('abcdef', 2);
  try
    Assert.WillRaise(procedure begin IsMacFile(InStream); end, EReadError);
  finally
    FreeAndNil(InStream);
  end;
end;


procedure TTestIOPlatformFile.TestReadFails_UnixToWin_Raises;
var InStream: TStuckStream; OutStream: TMemoryStream;
begin
  OutStream:= TMemoryStream.Create;
  InStream:= TStuckStream.Create('ab'#10'cdef', 2);
  try
    Assert.WillRaise(procedure begin UnixToWin(InStream, OutStream, NIL); end, EReadError);
  finally
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  end;
end;


procedure TTestIOPlatformFile.TestReadFails_WinToUnix_Raises;
var InStream: TStuckStream; OutStream: TMemoryStream;
begin
  OutStream:= TMemoryStream.Create;
  InStream:= TStuckStream.Create('ab'#13#10'cdef', 2);
  try
    Assert.WillRaise(procedure begin WinToUnix(InStream, OutStream, NIL); end, EReadError);
  finally
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  end;
end;


procedure TTestIOPlatformFile.TestReadFails_MacToWin_Raises;
var InStream: TStuckStream; OutStream: TMemoryStream;
begin
  OutStream:= TMemoryStream.Create;
  InStream:= TStuckStream.Create('ab'#13'cdef', 2);
  try
    Assert.WillRaise(procedure begin MacToWin(InStream, OutStream); end, EReadError);
  finally
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  end;
end;


procedure TTestIOPlatformFile.TestReadFails_AnyToWin_Raises;
var InStream: TStuckStream; OutStream: TMemoryStream;
begin
  OutStream:= TMemoryStream.Create;
  InStream:= TStuckStream.Create('ab'#13'cd'#10'ef', 2);
  try
    Assert.WillRaise(procedure begin AnyToWin(InStream, OutStream, NIL); end, EReadError);
  finally
    FreeAndNil(InStream);
    FreeAndNil(OutStream);
  end;
end;


{ Every WriteBuffer line of the four converters: the text and the number of the write that fails select the line }
procedure TTestIOPlatformFile.TestWriteFails_AllConverters_Raise;

  procedure check(CONST Name, Content: string; FailAt: Integer; Convert: TProc<TStream, TStream>);
  var
    InStream: TMemoryStream;
    OutStream: TFullStream;
  begin
    OutStream:= TFullStream.Create(FailAt);
    InStream:= CreateTestStream(TEncoding.ASCII.GetBytes(Content));
    try
      Assert.WillRaise(procedure begin Convert(InStream, OutStream); end, EWriteError, Name);
    finally
      FreeAndNil(InStream);
      FreeAndNil(OutStream);
    end;
  end;

var
  ToWin, ToUnix, FromMac, FromAny: TProc<TStream, TStream>;
begin
  ToWin  := procedure(Src, Dst: TStream) begin UnixToWin(Src, Dst, NIL); end;
  ToUnix := procedure(Src, Dst: TStream) begin WinToUnix(Src, Dst, NIL); end;
  FromMac:= procedure(Src, Dst: TStream) begin MacToWin (Src, Dst);      end;
  FromAny:= procedure(Src, Dst: TStream) begin AnyToWin (Src, Dst, NIL); end;

  check('UnixToWin, the line ending', #10,    1, ToWin);
  check('UnixToWin, a letter',        'a',    1, ToWin);
  check('WinToUnix, a letter',        'a',    1, ToUnix);
  check('MacToWin, the line ending',  #13'a', 1, FromMac);
  check('MacToWin, a letter',         'a',    1, FromMac);
  check('MacToWin, CR at the end',    'a'#13, 2, FromMac);
  check('AnyToWin, CR',               #13'a', 1, FromAny);
  check('AnyToWin, LF',               #10,    1, FromAny);
  check('AnyToWin, a letter',         'a',    1, FromAny);
  check('AnyToWin, CR at the end',    'a'#13, 2, FromAny);
end;


{ A<CR>B in UTF-16, little endian: the byte-level conversion would write a broken file and report success }
procedure TTestIOPlatformFile.TestFileConverters_Utf16_RaiseWriteNothing;
var
  Source, Dest: string;
begin
  Source:= TPath.Combine(FTestDir, 'utf16.txt');
  Dest  := TPath.Combine(FTestDir, 'utf16 out.txt');
  TFile.WriteAllBytes(Source, TBytes.Create($FF, $FE, $41, 0, $0D, 0, $42, 0));

  Assert.WillRaise(procedure begin WinToUnix(Source, Dest, NIL); end, Exception, 'WinToUnix');
  Assert.WillRaise(procedure begin UnixToWin(Source, Dest, NIL); end, Exception, 'UnixToWin');
  Assert.WillRaise(procedure begin MacToWin (Source, Dest);      end, Exception, 'MacToWin');
  Assert.WillRaise(procedure begin AnyToWin (Source, Dest, NIL); end, Exception, 'AnyToWin');
  Assert.IsFalse(FileExists(Dest), 'No output file must be written');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestIOPlatformFile);

end.
