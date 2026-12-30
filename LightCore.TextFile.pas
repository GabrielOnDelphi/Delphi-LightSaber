unit LightCore.TextFile;

{=============================================================================================================
   Gabriel Moraru
   2026.12.29
--------------------------------------------------------------------------------------------------------------
   Features:

     * Write string to file
     * UTF
       ~ Convert between ANSI and UTF8
       ~ BOM
       ~ Encoding detection
     * Raw bytes (not a file) to string: UTF-16, OEM code page
     * TryLoadTextFile: a whole file to string, for a file that other programs write at the same time. It never raises for a file fault, it says why

       Wikipedia:
       The UTF-8 representation of the BOM is the (hexadecimal) byte sequence EF BB BF .
       The Unicode Standard permits the BOM in UTF-8, but does not require or recommend its use.

--------------------------------------------------------------------------------------------------------------
   Also see cmPlatformFile.pas:
       IsMacFile
       GetEnterType
       WinToUnix, UnixToWin, MacToWin

   New:
      Delphi 12 allows us to use enumerators to read a file line by line:
        for var Line in TFile.GetLinesEnumerator(FileName)
          do Memo1.Lines.Add(Line);

       Note: TFileStream can also do something similar by using ReadLine:
         while not Reader.EndOfStream
           do Line := Reader.ReadLine;

      GabrielMoraru.com/new-feature-in-delphi-12-getlinesenumerator-for-reading-text-files-line-by-line/

--------------------------------------------------------------------------------------------------------------
   Tester app:
      c:\Projects\Project Support\Tool - Light Delphi utilities (DUT)\LDU.dpr
=============================================================================================================}

INTERFACE

USES
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  System.IOUtils, System.SysUtils, System.Classes;



{--------------------------------------------------------------------------------------------------
   READ/WRITE
--------------------------------------------------------------------------------------------------}
 TYPE
   TWriteOperation= (woAppend, woOverwrite);
   TWritePreamble = (wpOff, wpOn, wpAuto);

 procedure StringToFile         (CONST FileName: string; CONST aString: String; WriteOp: TWriteOperation= woOverwrite; WritePreamble: TWritePreamble= wpAuto);
 function  StringFromFile       (CONST FileName: string; Enc: TEncoding= Nil): string;

 function  StringFromFileExists (CONST FileName: string): String;                                  { Read file IF it exists. Otherwise, return '' }

 function  StringFromFileTSL    (CONST FileName: string; Enc: TEncoding= NIL): TStringList;        { Returns a TSL instead of a string. The caller has to free the result }

 // ANSI
 function  StringFromFileA      (CONST FileName: string): AnsiString;                              { Read a WHOLE file and return its content as String. Also see this: http://www.fredshack.com/docs/delphi.html }
 procedure StringToFileA        (CONST FileName: string; CONST aString: AnsiString; WriteOp: TWriteOperation);  overload;
 procedure StringToFileA        (CONST FileName: string; CONST aString: String;     WriteOp: TWriteOperation);  overload;
 function  StringFromFileStart  (CONST FileName: string; Count: Cardinal): AnsiString;

{--------------------------------------------------------------------------------------------------
   UTILS
--------------------------------------------------------------------------------------------------}
 function  FirstLineFromFile     (CONST FileName: string): string;

 function  CountLines            (CONST Filename: string; CONST BufferSize: Cardinal= 128000): Int64;                     { Opens a LARGE text file and counts how many lines it has. It does this by loading a small portion of the file in a RAM buffer }
 function  CountCharAppearance   (CONST FileName: string; C: AnsiChar; CONST StopAt: Int64= 0): Int64;                    { Reads the file in chunks, so it works on files of any size. StopAt > 0: stop reading once the count reaches StopAt }
 procedure GenerateRandomTextFile(CONST Filename: string; NoOfLines: Integer);


{--------------------------------------------------------------------------------------------------
   UTF8 helpers
--------------------------------------------------------------------------------------------------}
 function  FileHasBOM          (CONST FileName: string): Boolean;

 function  DetectFileEncoding  (CONST FileName: string): TEncoding;

 function  IsValidUtf8File     (CONST FileName: string): Boolean;
 function  IsValidUtf8Stream   (Stream: TStream): Boolean;

 function  ContainsUnicodeChars(CONST S: string): Boolean;

 function  ConvertToAnsi       (CONST FileName: string): Boolean;
 procedure ConvertToUTF        (CONST FileName: string);

 function  ForceAddBOM         (CONST FileName: string): Boolean;
 function  ForceRemoveBOM      (CONST FileName: string): Boolean;


{--------------------------------------------------------------------------------------------------
   READ A FILE THAT OTHER PROGRAMS WRITE

   Sharing    opened with fmShareDenyNone, so the program that writes the file is not disturbed. StringFromFile fails while another program has the file open for writing.
   Size       a file larger than MaxSize is refused before it is read.
   Short read a file that gets shorter while it is read is an error (tfsShrank), never half a text.
   Encoding   a byte-order mark of UTF-8, UTF-16 LE or UTF-16 BE is honoured and removed. Without one the bytes are UTF-8, never ANSI.
   Bad bytes  a byte that is not valid UTF-8 becomes U+FFFD, the file is still read, and BadBytes is TRUE.
--------------------------------------------------------------------------------------------------}
 function  LastLineIsClosed    (CONST FileName: string): Boolean;                                  { FALSE: the last line has no line feed (a text editor may leave it open), so a line that is added now would continue it. TRUE also when there is no file or it is empty }
 function  SameBytes           (CONST A, B: TBytes): Boolean;

{$IFDEF MSWINDOWS}
CONST
  MAX_TEXT_FILE = 32 * 1024 * 1024;   { The default limit: more than any list, prompt or settings file needs }

TYPE
  TTextFileStatus = (
    tfsOk,
    tfsOpenFailed,     { OsError says why }
    tfsTooBig,         { Size holds the size found }
    tfsReadFailed,     { OsError says why }
    tfsShrank);        { The file ended before the size it had when it was opened }

  TTextFileContent = record
    Status  : TTextFileStatus;
    OsError : Cardinal;     { The Windows error code; 0 when Windows reported none }
    Size    : Int64;        { In bytes }
    Text    : string;       { '' unless Status = tfsOk }
    BadBytes: Boolean;      { TRUE: some bytes were not valid UTF-8 and show as U+FFFD }
    function ErrorText: string;   { Why the file could not be read, for the user; '' when Status = tfsOk }
  end;

 function  TryLoadTextFile     (CONST FileName: string; OUT Content: TTextFileContent; MaxSize: Int64= MAX_TEXT_FILE): Boolean;   { The whole file as text. TRUE when Status = tfsOk }
 function  TryReadTextHandle   (Handle: THandle; Size: Integer; OUT Content: TTextFileContent): Boolean;   { The second half of TryLoadTextFile: reads Size bytes from the current position of an open file and decodes them. Does not close Handle }
 function  BytesToText         (CONST Bytes: TBytes; OUT BadBytes: Boolean): string;               { By the rules of encoding above. Never raises }
{$ENDIF}


{--------------------------------------------------------------------------------------------------
   BYTES TO STRING
   For text that does not come from a file, such as the output of a program
--------------------------------------------------------------------------------------------------}
 function  HasUtf16Mark        (CONST Bytes: TBytes): Boolean;                                     { TRUE if Bytes start with the UTF-16 little-endian byte order mark, FF FE }
 function  LooksLikeUtf16      (CONST Bytes: TBytes): Boolean;                                     { A guess, for text without a byte order mark: UTF-16 (TRUE) or the OEM code page (FALSE) }
 function  Utf16ToStr          (CONST Bytes: TBytes; Start: Integer): string;                      { Start: index of the first byte to convert. 2 skips the byte order mark }
 {$IFDEF MSWINDOWS}
 function  OemToStr            (CONST Bytes: TBytes): string;                                      { From the OEM code page (the old DOS character set). Zeros are left out }
 {$ENDIF}


IMPLEMENTATION
USES
   LightCore, LightCore.StreamBuff, LightCore.IO;

CONST
  { POSIX file permissions for TFileStream.Create's 3rd parameter (Rights).
    On Windows, FileCreate and FileOpen ignore it: the sharing mode is a part of the 2nd parameter (Mode).
    On POSIX (Android/macOS/Linux), it's passed directly to __open() as the mode_t permission bits.
    WARNING: Do NOT pass fmShareDenyWrite ($0020) as Rights on POSIX — it maps to
    octal 0o40 (group-read only), leaving the owner with NO permissions.
    438 decimal = 0o666 octal = rw-rw-rw- (the process umask will further restrict). }
  {$IFDEF MSWINDOWS}
  FILE_RIGHTS = fmShareDenyWrite;
  {$ELSE}
  FILE_RIGHTS = 438;  // 0o666 = rw-rw-rw-
  {$ENDIF}

  { Mode for TFileStream.Create when text is added to an existing file.
    Windows: without a sharing mode, the file cannot be opened while any other program has it open, not even for reading.
    With fmShareDenyWrite, a program that reads the file does not disturb, if it opened the file with fmShareDenyNone. A second writer stays locked out.
    A reader that opened the file with fmShareDenyWrite forbids the write itself: EFOpenError.
    POSIX: no sharing mode, because FileOpen would then ask for a lock (fcntl) and fail when it does not get it. }
  {$IFDEF MSWINDOWS}
  APPEND_MODE = fmOpenReadWrite OR fmShareDenyWrite;
  {$ELSE}
  APPEND_MODE = fmOpenReadWrite;
  {$ENDIF}

{--------------------------------------------------------------------------------------------------
   WRITE TEXT
   Also see: LightCore.StreamFile.pas.StringFromFileStart
--------------------------------------------------------------------------------------------------}

{ Write Unicode strings to a UTF8 file.
  FileName must be a full path. If the path does not exist it is created.
  It can also write a preamble.
  Based on: http://stackoverflow.com/questions/35710087/how-to-save-classic-delphi-string-to-disk-and-read-them-back/36106740#36106740  }
procedure StringToFile(CONST FileName: string; CONST aString: String; WriteOp: TWriteOperation= woOverwrite; WritePreamble: TWritePreamble= wpAuto);
VAR
   Stream: TFileStream;
   Preamble: TBytes;
   sUTF8: RawByteString;
   aMode: Integer;
   NeedsPreamble: Boolean;
   Dir: string;
begin
  Dir:= ExtractFilePath(FileName);
  if Dir <> ''
  then ForceDirectoriesE(Dir);      { Raises if the folder cannot be created. The exception carries the Windows reason text. }

  if (WriteOp= woAppend)
  AND FileExists(FileName)
  then aMode := APPEND_MODE
  else
    begin
      aMode := fmCreate;
      {$IFNDEF MSWINDOWS}
      // On POSIX, remove existing file before recreating — old files may have wrong permissions.
      // See FILE_RIGHTS constant for details.
      LightCore.IO.TryDeleteFile(FileName);
      {$ENDIF}
    end;

  TRY
    Stream := TFileStream.Create(filename, aMode, FILE_RIGHTS);
    TRY
     if (WriteOp= woAppend)
     then Stream.Position:= Stream.Size  // Go to the end, to append
     else
       begin
         // We don't write BOM if we append text
         if WritePreamble = wpOn
         then NeedsPreamble:= TRUE
         else NeedsPreamble:= (WritePreamble = wpAuto) AND ContainsUnicodeChars(aString);

         if NeedsPreamble then
          begin
           Preamble := TEncoding.UTF8.GetPreamble;
           Stream.WriteBuffer(Preamble[0] {PAnsiChar(Preamble)^}, Length(Preamble));
          end;
       end;

     sUTF8 := UTF8Encode(aString);               { UTF16 to UTF8 encoding conversion. It will convert UnicodeString to WideString }
     Stream.WriteBuffer(PAnsiChar(sUTF8)^, Length(sUTF8));
    FINALLY
      FreeAndNil(Stream);
    END;

  EXCEPT
    on E: Exception DO
     begin
      { Re-raise the SAME object, so the class survives: a caller that catches EFCreateError (a file locked by another program) must still receive one.
        Until 2026.09.24 this raised a new plain Exception, and the "on EFCreateError" handlers around TRamLog.SaveAsText in DNA Baser could never fire. }
      E.Message:= 'Error writing to file '+ FileName+ ': '+ E.Message;
      RAISE;
     end;
  end;
end;



procedure StringToFileA (CONST FileName: string; CONST aString: String; WriteOp: TWriteOperation);
begin
 StringToFileA(FileName, AnsiString(aString), WriteOp);
end;


{ Read the first Count characters from a file.
  Returns ANSI string. }
function StringFromFileStart(CONST FileName: string; Count: Cardinal): AnsiString;
VAR StreamFile: TLightStream;
begin
  StreamFile:= TLightStream.CreateRead(FileName);   { CreateRead = fmOpenRead OR fmShareDenyWrite. Plain fmOpenRead is fmShareCompat which acts as EXCLUSIVE on Windows }
  TRY
    Result:= StreamFile.TryReadStringA(Count);
  FINALLY
    FreeAndNil(StreamFile);
  END;
end;





{--------------------------------------------------------------------------------------------------
   READ TEXT
   Also see: LightCore.StreamFile.pas.StringFromFileStart
--------------------------------------------------------------------------------------------------}

{ Tries to autodetermine the file type (ANSI, UTF8, UTF16, etc). Works with UNC paths.
  If the file does not exist, it raises an error unless, IgnoreExists is True.

  If it cannot detect the correct encoding automatically, we can force it to what we want by setting the second paramater.
      Example: System.SysUtils.TEncoding.UTF8
      However this is buggy! It will raise an exception if the file is ANSI but it contains high characters such as � (#189)
      See: https://stackoverflow.com/questions/35708827/what-could-cause-no-mapping-for-the-unicode-character-exists-in-the-target-mult }
function StringFromFile(CONST FileName: string; Enc: TEncoding= NIL): String;
begin
  if Enc = NIL
  then Result:= System.IOUtils.TFile.ReadAllText(FileName)
  else Result:= System.IOUtils.TFile.ReadAllText(FileName, Enc);
end;


{ Read file IF it exists. Otherwise, return '' }
function StringFromFileExists(CONST FileName: string): String;          // Works with UNC paths
begin
 if FileExists(FileName)
 then Result:= StringFromFile(FileName)
 else Result:= '';
end;


{ Read a WHOLE file and return its content as AnsiString.
  The function will not try to autodetermine file's type.
  It will simply read the file as ANSI.

  Also see this: http://www.fredshack.com/docs/delphi.html }
function StringFromFileA(CONST FileName: string): AnsiString;
VAR Stream: TFileStream;
begin
 Result:= '';

 Stream:= TFileStream.Create(FileName, fmOpenRead OR fmShareDenyNone);
 TRY
   if Stream.Size = 0 then Exit;  // Return empty string for empty files

   if Stream.Size>= High(Longint)
   then RAISE Exception.Create('Only files below 2GB are supported.'+ CRLFw+ FileName);

   SetString(Result, NIL, Stream.Size);
   Stream.ReadBuffer(Pointer(Result)^, Stream.Size);
 FINALLY
   FreeAndNil(Stream);
 END;
end;


procedure StringToFileA (CONST FileName: string; CONST aString: AnsiString; WriteOp: TWriteOperation);
VAR
   aMode: Integer;
   Stream: TFileStream;
   Dir: string;
begin
 Dir:= ExtractFilePath(FileName);
 if Dir <> ''
 then ForceDirectoriesE(Dir);       { Raises if the folder cannot be created. The exception carries the Windows reason text. }

 if (WriteOp= woAppend)
 AND FileExists(FileName)
 then aMode := APPEND_MODE
 else
   begin
     aMode := fmCreate;
     {$IFNDEF MSWINDOWS}
     // On POSIX, remove existing file before recreating — old files may have wrong permissions
     // from the previous fmShareDenyWrite-as-Rights bug (permissions 0o40 instead of 0o666).
     LightCore.IO.TryDeleteFile(FileName);
     {$ENDIF}
   end;

 Stream := TFileStream.Create(filename, aMode, FILE_RIGHTS);
 TRY
  if aMode = APPEND_MODE
  then Stream.Position:= Stream.Size; { Go to the end }

  Stream.WriteBuffer( PAnsiChar(aString)^, Length(aString) );
 FINALLY
   FreeAndNil(Stream);
 END;
end;


{ Example for the 'Enc' parameter: TEncoding.UTF8 }
function StringFromFileTSL(CONST FileName: string; Enc: TEncoding= NIL): TStringList;    // Works with UNC paths
begin
 Result:= TStringList.Create;
 TRY
   Result.Text:= StringFromFile(FileName, Enc);
 EXCEPT
   FreeAndNil(Result);   { Don't leak the list when the file is missing/unreadable }
   RAISE;
 END;
end;




{-----------------------------------------------------------------------------------------------------------------------
   LINES
-----------------------------------------------------------------------------------------------------------------------}
{ Returns the first line from a text file.
  Returns empty string if file is empty. }
function FirstLineFromFile(CONST FileName: string): string;
begin
  VAR TSL:= StringFromFileTSL(FileName);
  TRY
    if TSL.Count > 0
    then Result:= TSL[0]
    else Result:= '';
  FINALLY
    FreeAndNil(TSL);
  END;
end;

{ Opens a LARGE text file and counts how many lines it has.
  It uses RAM buffers.

  We only rely on LF which should be present on all OSes except old Mac:
      Windows                ->  CRLF
      Unix/Linux             ->  LF
      Mac OS (before OS X)   ->  CR
      Modern macOS           ->  LF

  Speed test
    File size: 150MB file
    Tester here: LightSaber\CubicCommonControls-Testers\CountLines tester\Tester.exe

    TFileStream (this): 15ms
    TLightStream  : 78ms
    Delphi's ReadLn   : 8518ms

  Buffer speed:
     1KB   = 31ms
     32KB  = 14.7ms
     64KB  = 14.5ms   <-- BEST
     256KB = 15ms
     512KB = 15ms
     2MB   = 16ms
   Same speed for SSD and HDD - probably because of OS buffering!

See also: http://www.delphipages.com/forum/showthread.php?t=201629 }


function CountLines(CONST Filename: string; CONST BufferSize: Cardinal= 128000): Int64;            { Source: http://www.delphipages.com/forum/showthread.php?t=201629 }
{TODO: use TBufferedFile }
VAR
   FS: TFileStream;
   bytes: array of Byte;
   i, iRead: Integer;
begin
 Result := 0;
 Assert(FileExists(FileName));
 SetLength(Bytes, BufferSize);
 FS := TFileStream.Create(Filename, fmOpenRead or fmShareDenyNone);
 TRY
  iRead := FS.Read(bytes[0], BufferSize);
  while iRead > 0 do
   begin
    for i := 0 to iRead - 1 do
     if (bytes[i] = 10)
     then Inc(Result);

    iRead := FS.Read(bytes[0], BufferSize);
   end;

  if FS.Size > 0 then
   begin
    { see if last line ends with a linefeed character }
    if FS.Size >= BufferSize
    then FS.Position :=  FS.Size-BufferSize         // Update to XE7. It was: FS.Seek(-BufferSize, soFromEnd)
    else FS.Position := 0;

    iRead := FS.Read(bytes[0], BufferSize);
    i := iRead - 1;

    { skip bytes < 9 or equal to Ctrl+Z (26) }
    WHILE (i > -1) AND ((bytes[i] < 9) OR (bytes[i] = 26))
     DO Dec(i);

    if (i > -1) AND (bytes[i] <> 10)
    then Inc(Result);
   end;

 FINALLY
  FreeAndNil(FS);
 END;
end;



{ Counts how many times the byte C appears in a file.
  Reads the file in 64KB chunks via TFileStream.ReadBuffer and scans each chunk byte-by-byte.
  Treats the file as raw bytes — no encoding interpretation, no length prefix.
  StopAt > 0: stops reading once the count reaches StopAt and returns StopAt. Use it to ask "does C appear at least N times?" without reading a large file to its end. }
function CountCharAppearance(CONST FileName: string; C: AnsiChar; CONST StopAt: Int64= 0): Int64;
CONST
   BufferSize = 64 * 1024;     // 64KB — same sweet spot as CountLines
VAR
   FS: TFileStream;
   Buffer: array of Byte;
   i, BytesRead: Integer;
   Target: Byte;
begin
  Result:= 0;
  Target:= Byte(C);
  SetLength(Buffer, BufferSize);
  FS:= TFileStream.Create(FileName, fmOpenRead OR fmShareDenyNone);
  TRY
    BytesRead:= FS.Read(Buffer[0], BufferSize);
    WHILE BytesRead > 0 DO
      begin
        for i:= 0 to BytesRead - 1 do
          if Buffer[i] = Target then
           begin
            Inc(Result);
            if Result = StopAt then EXIT;   { StopAt = 0 never matches here, because Result is at least 1 }
           end;
        BytesRead:= FS.Read(Buffer[0], BufferSize);
      end;
  FINALLY
    FreeAndNil(FS);
  END;
end;




{-------------------------------------------------------------------------------------------------------------
   TEST IsUTF8
-------------------------------------------------------------------------------------------------------------}
TYPE
  TBomBuffer= array[1..3] of Byte;


{ Returns true if this file contains UTF8 sequences.
  Useful for files that don't have BOM.

  Theory:
    Valid UTF8 has a specific binary format.
    If it's a single byte UTF8 character, then it is always of form '0xxxxxxx', where 'x' is any binary digit.
    If it's a two byte UTF8 character, then it's always of form '110xxxxx10xxxxxx'."

  How does it work
    For each chunk/buffer:
      It examines each byte to determine the length of the UTF-8 sequence (1 to 4 bytes).
      It checks if the first byte of each sequence is valid according to UTF-8 rules.
      For multi-byte sequences, it verifies that each continuation byte is valid (starts with '10' in binary).
      It rejects overlong forms, surrogates and codes above U+10FFFF.
      If any invalid byte or sequence is found, it exits with False.
    At the end it checks if the last chunk (which may be partial) ends with an incomplete multi-byte sequence.
  }

{ ALSO SEE TEncoding.GetBufferEncoding!!!!!!!!!!!!!!!!!!!! }

function IsValidUtf8File(const FileName: string): Boolean;
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result:= IsValidUtf8Stream(Stream);
  finally
    FreeAndNil(Stream);
  end;
end;

function DetectFileEncoding(const FileName: string): TEncoding;
begin
  if FileHasBOM(FileName)
  then Result:= TEncoding.UTF8
  else
    if IsValidUtf8File(FileName)       // If no BOM, check if the content is valid UTF-8
    then Result:= TEncoding.UTF8   // file is valid UTF-8 without BOM
    else Result := TEncoding.ANSI; // assume ANSI
end;


{ Reads the stream from its start. How it works: see the comment above IsValidUtf8File }
function IsValidUtf8Stream(Stream: TStream): Boolean;
const
  BufferSize = 8192;    // Read in 8KB chunks
var
  Buffer: array[0..BufferSize-1] of Byte;
  I, BytesRead: Integer;
  SequenceLen: Integer;
begin
  Result := True;       // Assume valid UTF-8 unless proven otherwise
  Stream.Position := 0;
  repeat
    BytesRead := Stream.Read(Buffer[0], BufferSize);
    if BytesRead = 0 then Break;

    I := 0;
    while I < BytesRead do
    begin
      if Buffer[I] <= 127 then
        SequenceLen := 1                              // ASCII (single byte)
      else if (Buffer[I] and $E0) = $C0 then
        SequenceLen := 2                              // 110xxxxx 10xxxxxx
      else if (Buffer[I] and $F0) = $E0 then
        SequenceLen := 3                              // 1110xxxx 10xxxxxx 10xxxxxx
      else if (Buffer[I] and $F8) = $F0 then
        SequenceLen := 4                              // 11110xxx 10xxxxxx 10xxxxxx 10xxxxxx
      else
        Exit(False);                                  // Invalid first byte

      // Sequence extends beyond this chunk?
      if I + SequenceLen > BytesRead then
        if BytesRead < BufferSize
        then Exit(False)                  // Last chunk: stream really ends with an incomplete sequence
        else
          begin                           // Chunk boundary: rewind to the sequence start and validate it in the next chunk
            Stream.Position := Stream.Position - (BytesRead - I);
            Break;
          end;

      for var J := 1 to SequenceLen - 1 do
        if (Buffer[I + J] and $C0) <> $80 then
          Exit(False);                                // Invalid continuation byte

      { Bytes of the right form that are still not UTF-8. Source: RFC 3629, section 4, https://www.rfc-editor.org/rfc/rfc3629
        Overlong = a code written with more bytes than it needs. Surrogate = U+D800 to U+DFFF, which only UTF-16 uses. The last valid code is U+10FFFF }
      case Buffer[I] of
        $C0, $C1: Exit(False);                                  // Overlong, below U+0080
        $E0: if Buffer[I + 1] < $A0 then Exit(False);           // Overlong, below U+0800
        $ED: if Buffer[I + 1] > $9F then Exit(False);           // Surrogate
        $F0: if Buffer[I + 1] < $90 then Exit(False);           // Overlong, below U+10000
        $F4: if Buffer[I + 1] > $8F then Exit(False);           // Above U+10FFFF
        $F5..$F7: Exit(False);                                  // Above U+10FFFF
      end;

      Inc(I, SequenceLen);
    end;
  until BytesRead < BufferSize;
  // NOTE: no "last byte is a continuation byte" check here! A valid stream ENDS with continuation
  // bytes whenever its last character is multi-byte (e.g. 'café' ends with $A9). Incomplete sequences are already rejected above.
end;



{-------------------------------------------------------------------------------------------------------------
   BOM
-------------------------------------------------------------------------------------------------------------}

function StreamHasBOM(InpStream: TFileStream): Boolean;
var Buffer: TBomBuffer;
begin
  if InpStream.Size < 3 then Exit(FALSE); // File too small for BOM

  InpStream.Read(Buffer, SizeOf(Buffer));
  InpStream.Seek(0, soFromBeginning);  // Rewind the stream

  Result:= (Buffer[1] = $EF)
       AND (Buffer[2] = $BB)
       AND (Buffer[3] = $BF);
end;


function FileHasBOM(const FileName: string): Boolean;
begin
  var InpStream:= TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    Result:= StreamHasBOM(InpStream);
  finally
    FreeAndNil(InpStream);
  end;
end;






{-------------------------------------------------------------------------------------------------------------
   CONVERT
-------------------------------------------------------------------------------------------------------------}

procedure ConvertToUTF(CONST FileName: string);
var
  FileContent: string;
  DetectedEncoding: TEncoding;
begin
  DetectedEncoding := LightCore.TextFile.DetectFileEncoding {was DetectEncoding}(FileName);                      // Detect the file's encoding (UTF-8 with BOM, UTF-8 without BOM, or ANSI)
  FileContent      := TFile.ReadAllText(FileName, DetectedEncoding); // Read the file content using the detected encoding
  StringToFile(FileName, FileContent, woOverwrite, wpOn);            // Write the file back in UTF-8 encoding with BOM
end;



{ Converts UTF8 to ANSI }
function ConvertToAnsi(CONST FileName: string): boolean;
var
  OutFileName: string;
begin
  Result:= LightCore.TextFile.DetectFileEncoding {was DetectEncoding}(FileName)= TEncoding.UTF8;
  if Result then
    begin
      OutFileName:= FileName+ '.temp';
      StringToFileA(OutFileName, StringFromFile(FileName, TEncoding.UTF8), woOverwrite);   { StringFromFile cuts the BOM. With it, the ANSI output would start with a '?' }

      // Replace the original file with the one
      BackupFileBak(FileName);
      if NOT AtomicReplaceFile(OutFileName, FileName)
      then raise EInOutError.Create('Cannot replace the file: '+ FileName);
    end;
end;








{-------------------------------------------------------------------------------------------------------------
   BRUTE FORCE
-------------------------------------------------------------------------------------------------------------}

{ Adds the BOM only if the file is not empty and does not have BOM already.
  Warning. Does this with brute force (no text conversion).
  Returns a TSearchResult that indicates if the file was found without BOM.
  Works. }
function ForceAddBOM(const FileName: string): Boolean;
var
  OutStream, InpStream: TFileStream;
  OutFileName: string;
  Buffer: TBomBuffer;
begin
  OutFileName:= FileName+ '.temp';
  InpStream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    if StreamHasBOM(InpStream) then Exit(False);

    OutStream := TFileStream.Create(OutFileName, fmCreate);
    try
      Buffer[1]:= $EF;
      Buffer[2]:= $BB;
      Buffer[3]:= $BF;
      OutStream.WriteBuffer(Buffer, SizeOf(Buffer));
      OutStream.CopyFrom(InpStream, InpStream.Size);
    finally
      FreeAndNil(OutStream);
    end;
  finally
    FreeAndNil(InpStream); // Close file so we can
  end;

  // Replace the original file with the one
  BackupFileBak(FileName);
  if NOT AtomicReplaceFile(OutFileName, FileName)
  then raise EInOutError.Create('Cannot replace the file: '+ FileName);

  Result:= True;  // We indicate that we added BOM
end;


{ Remove BOM with brute force (no text conversion) }
function ForceRemoveBOM(CONST FileName: string): Boolean;
var
  OutStream, InpStream: TFileStream;
begin
  VAR OutFileName:= FileName+ '.temp';

  InpStream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    if not StreamHasBOM(InpStream) then Exit(False);

    // Move cursor past BOM
    InpStream.Seek(3, soFromBeginning);

    OutStream:= TFileStream.Create(OutFileName, fmCreate);
    try
      if InpStream.Size > 3
      then OutStream.CopyFrom(InpStream, InpStream.Size - 3);
      { Size = 3 means BOM-only file -> output stays empty. Calling CopyFrom with Count=0 would copy the WHOLE stream (BOM included) because TStream.CopyFrom treats Count<=0 as "copy everything from position 0"! }
    finally
      FreeAndNil(OutStream);
    end;
  finally
    FreeAndNil(InpStream);
  end;

  // Replace the original file with the one
  BackupFileBak(FileName);
  if NOT AtomicReplaceFile(OutFileName, FileName)
  then raise EInOutError.Create('Cannot replace the file: '+ FileName);

  Result:= True;                     // We indicate that we removed BOM
end;


function ContainsUnicodeChars(const S: string): Boolean;
begin
  for VAR I := 1 to Length(S) do
    if Ord(S[I]) > 127 then Exit(True);
  Result := False;
end;


{-------------------------------------------------------------------------------------------------------------
   BYTES TO STRING
-------------------------------------------------------------------------------------------------------------}

{ In UTF-16 the letters of the Latin alphabet, the digits, the spaces and the line breaks have a zero as their second byte.
  Text in the OEM code page has no zeros, and its line breaks are the bytes 13 and 10 side by side. }
function LooksLikeUtf16(CONST Bytes: TBytes): Boolean;
VAR
  i, ZeroFirst, ZeroSecond: Integer;
  HasLineBreak: Boolean;
begin
  ZeroFirst   := 0;
  ZeroSecond  := 0;
  HasLineBreak:= FALSE;
  for i:= 0 to High(Bytes) do
    if Bytes[i] = 0 then
      if Odd(i) then
        begin
          Inc(ZeroSecond);
          if Bytes[i-1] = 10
          then HasLineBreak:= TRUE;
        end
      else Inc(ZeroFirst)
    else
      if (i > 0) AND (Bytes[i] = 10) AND (Bytes[i-1] = 13)
      then EXIT(FALSE);

  { A Chinese text has few zeros, but it has line breaks. A text without a line break must be mostly Latin: one stray zero in an OEM text is no proof }
  Result:= (ZeroSecond > ZeroFirst)
       AND (HasLineBreak OR (ZeroSecond * 2 > Length(Bytes) DIV 2));
end;


function HasUtf16Mark(CONST Bytes: TBytes): Boolean;
begin
  Result:= (Length(Bytes) >= 2) AND (Bytes[0] = $FF) AND (Bytes[1] = $FE);
end;


{ An odd last byte is no character }
function Utf16ToStr(CONST Bytes: TBytes; Start: Integer): string;
begin
  Result:= TEncoding.Unicode.GetString(Bytes, Start, ((Length(Bytes) - Start) DIV 2) * 2);
end;


{$IFDEF MSWINDOWS}
{ OEM code page. The zeros are left out: when one of several programs wrote UTF-16, its Latin text stays readable }
function OemToStr(CONST Bytes: TBytes): string;
VAR
  Ansi: AnsiString;
  i, Len: Integer;
begin
  SetLength(Ansi, Length(Bytes));
  Len:= 0;
  for i:= 0 to High(Bytes) do
    if Bytes[i] <> 0 then
      begin
        Inc(Len);
        Ansi[Len]:= AnsiChar(Bytes[i]);
      end;
  if Len = 0 then EXIT('');
  SetLength(Ansi, Len);
  OemToAnsiBuff(PAnsiChar(Ansi), PAnsiChar(Ansi), Len);
  Result:= string(Ansi);
end;

{$ENDIF}


{--------------------------------------------------------------------------------------------------
   READ A FILE THAT OTHER PROGRAMS WRITE
--------------------------------------------------------------------------------------------------}

function LastLineIsClosed(CONST FileName: string): Boolean;
VAR
  Stream: TFileStream;
  Last: Byte;
begin
  if NOT FileExists(FileName) then EXIT(TRUE);
  Stream:= TFileStream.Create(FileName, fmOpenRead OR fmShareDenyNone);
  TRY
    if Stream.Size = 0 then EXIT(TRUE);
    Stream.Seek(Int64(-1), soEnd);
    Stream.ReadBuffer(Last, 1);
    Result:= Last = 10;
  FINALLY
    FreeAndNil(Stream);
  END;
end;


function SameBytes(CONST A, B: TBytes): Boolean;
begin
  Result:= (Length(A) = Length(B)) AND ((Length(A) = 0) OR CompareMem(@A[0], @B[0], Length(A)));
end;


{$IFDEF MSWINDOWS}
function TTextFileContent.ErrorText: string;
begin
  case Status of
    tfsOpenFailed: Result:= 'Cannot open the file: ' + SysErrorMessage(OsError);
    tfsTooBig    : Result:= 'The file is too big: ' + IntToStr(Size) + ' bytes';
    tfsReadFailed: Result:= 'Cannot read the file: ' + SysErrorMessage(OsError);
    tfsShrank    : Result:= 'Cannot read the file: it got shorter while it was read';
  else
    Result:= '';
  end;
end;


{ TEncoding.UTF8.GetString is not used for a text with bad bytes: that encoding is created with MB_ERR_INVALID_CHARS and raises
  (System.SysUtils.pas, TUTF8Encoding.Create). }
function BytesToText(CONST Bytes: TBytes; OUT BadBytes: Boolean): string;
VAR
  Len, Start: Integer;
  Lenient: TEncoding;
begin
  BadBytes:= FALSE;
  Len:= Length(Bytes);

  { UTF-16 with a byte-order mark. An odd last byte is ignored. }
  if HasUtf16Mark(Bytes)
  then EXIT(Utf16ToStr(Bytes, 2));
  if (Len >= 2) AND (Bytes[0] = $FE) AND (Bytes[1] = $FF)
  then EXIT(TEncoding.BigEndianUnicode.GetString(Bytes, 2, ((Len - 2) DIV 2) * 2));

  { UTF-8, with or without a byte-order mark }
  Start:= 0;
  if (Len >= 3) AND (Bytes[0] = $EF) AND (Bytes[1] = $BB) AND (Bytes[2] = $BF)
  then Start:= 3;
  if Start = Len then EXIT('');

  if TEncoding.UTF8.IsBufferValid(@Bytes[Start], Len - Start)
  then EXIT(TEncoding.UTF8.GetString(Bytes, Start, Len - Start));

  BadBytes:= TRUE;
  Lenient:= TMBCSEncoding.Create(CP_UTF8, 0, 0);   { Flags 0: no MB_ERR_INVALID_CHARS, so Windows puts U+FFFD for a broken byte }
  TRY
    Result:= Lenient.GetString(Bytes, Start, Len - Start);
  FINALLY
    FreeAndNil(Lenient);
  END;
end;


function TryReadTextHandle(Handle: THandle; Size: Integer; OUT Content: TTextFileContent): Boolean;
VAR
  Bytes: TBytes;
  Done, Got: Integer;
begin
  Content:= Default(TTextFileContent);
  Content.Size:= Size;
  SetLength(Bytes, Size);
  Done:= 0;
  while Done < Size do
    begin
      Got:= FileRead(Handle, Bytes[Done], Size - Done);
      if Got < 0 then
        begin
          Content.OsError:= GetLastError;   { First, before any other call can overwrite it }
          Content.Status := tfsReadFailed;
          EXIT(FALSE);
        end;
      if Got = 0 then
        begin
          Content.Status:= tfsShrank;
          EXIT(FALSE);
        end;
      Inc(Done, Got);
    end;

  Content.Text:= BytesToText(Bytes, Content.BadBytes);
  Result:= TRUE;
end;


{ FileOpen, not TFileStream.Create: the EFOpenError of TFileStream.Create says "Cannot create file" also for a read
  (SFCreateErrorEx, System.Classes.pas) and repeats the path. }
function TryLoadTextFile(CONST FileName: string; OUT Content: TTextFileContent; MaxSize: Int64= MAX_TEXT_FILE): Boolean;
VAR
  Handle: THandle;
  Size: Int64;
begin
  Assert(MaxSize <= MaxInt, 'TryLoadTextFile: MaxSize must fit an Integer');
  Content:= Default(TTextFileContent);

  Handle:= FileOpen(FileName, fmOpenRead OR fmShareDenyNone);
  if Handle = INVALID_HANDLE_VALUE then
    begin
      Content.OsError:= GetLastError;
      Content.Status := tfsOpenFailed;
      EXIT(FALSE);
    end;

  TRY
    Size:= FileSeek(Handle, Int64(0), 2);
    if Size < 0 then
      begin
        Content.OsError:= GetLastError;
        Content.Status := tfsReadFailed;
        EXIT(FALSE);
      end;
    if Size > MaxSize then
      begin
        Content.Size  := Size;
        Content.Status:= tfsTooBig;
        EXIT(FALSE);
      end;
    FileSeek(Handle, Int64(0), 0);
    Result:= TryReadTextHandle(Handle, Integer(Size), Content);
  FINALLY
    FileClose(Handle);
  END;
end;
{$ENDIF}


{ Creates a file that contains random strings. NoOfLines=10000000 creates a files of about 140MB }
procedure GenerateRandomTextFile(CONST Filename: string; NoOfLines: Integer);
VAR
   s: string;
   i: integer;
begin
  s:= '';
  for i := 1 to NoOfLines
    DO s:= s+ GenerateRandString(5, 20)+ CRLFw;
  stringtofile(FileName, s);
end;



end.
