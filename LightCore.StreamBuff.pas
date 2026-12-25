UNIT LightCore.StreamBuff;

{=============================================================================================================
   2026.11.04
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Extends TBufferedFileStream.
   Damaged data (a length or a count that does not fit, a checkpoint that does not match) raises EStreamDataError (LightCore.Types).
   Ideal for multiple consecutive small reads or writes.
   Specially designed for saving your classes to disk.

   Article: www.GabrielMoraru.com/saving-an-object-to-disk-file
--------------------------------------------------------------------------------------------------------------

   [FEATURES]

      This class adds new functionality that does not exist in Delphi's original stream classes:
       - Stream versioning
       - Read/Write Boolean
       - Read/Write String
       - Read/Write Integer
       - Read/Write Cardinal
       - Read/Write Date
       - Read/Write Mac files (inverted endianness)
       - etc

      Stream versioning:
        This class offers embedded support for file versioning and signature (magic number).
        By using WriteHeader you can put a unique identifier in each of your file.
        Later you can user ReadHeader to verify that your program is trying to read a file that is yours. This prevent the user from feeding the wrong file an input into your program.
        Even more, this class allows you to expand your class - add new fields that are saved to disk while keeping the file format backword compatible.


    [HOW TO USE IT]

       Call Load in your class constructor.
       Call Save in your class destructor.

       procedure TMyClass.Load(Stream: TLightStream);
       begin
         if NOT Stream.ReadHeader('MySignature', 1)          // Is the file valid?
         then RAISE Exception.Create('Cannot load data!');
         FSomeField:= Stream.ReadInteger;                    // Read your fields
         ...
       end;

       procedure TMyClass.Save(Stream: TLightStream);
       begin
         Stream.WriteHeader('MySignature', 1);
         Stream.WriteInteger(FSomeField);                    // Write your fields
         ...
       end;

       See the attached demo project for a full example.


   [CONSTRUCTORS]

      Use the classic constructor:
         Create(FileName, fmOpenRead)                -> to read
         Create(FileName, fmOpenWrite OR fmCreate)   -> to write to existing or create new file if none exists
      Or use the new constructor:
        constructor CreateRead (FileName);           -> to read
        constructor CreateWrite(FileName);           -> to write to existing or create new file if none exists

      File Mode:
         fmOpenRead      - Open the file for reading only.
         fmOpenWrite     - Open the file for writing only. Writing to the file completely REPLACES the current contents.
         fmOpenReadWrite - Open the file to modify the current contents rather than replace them.
         fmCreate        - Create a file with the given name. If a file with the given name exists, override the existing file and open it in write mode. Destroys any file that's already there. (size will be zero)

         Both fmOpenWrite and fmOpenReadWrite can be used to append a file except that fmOpenWrite won't allow reading the file.
         One should remember to set the file position to the end of file prior writing it. Otherwise it will replace the existing data.

--------------------------------------------------------------------------------------------------------------

   TBufferedFileStream INFO
      TBufferedFileStream provides VERY fast reading/writing access to a file.
      TBufferedFileStream will not give performance gain, when there are random position reads or writes, or large reads or writes.
      TLightStream can be used as a drop-in replacement for TBufferedFileStream/TFileStream.
      TLightStream Speed
         When reading character by character, the new System.Classes.TBufferedFileStream seems to be 210% faster than LightCore.StreamBuffHefferman

--------------------------------------------------------------------------------------------------------------

   DEMO/TESTER
      LightSaber\Demo\Core\Demo LightCore StreamBuffer\Demo_FileStream.dpr

=============================================================================================================}

INTERFACE

USES
   System.SysUtils, System.Classes, System.Types, System.Math, LightCore, LightCore.Types;

TYPE
  { Raised by ReadByteChunk when the length prefix asks for more bytes than the stream still holds (a damaged file).
    Descends from EStreamDataError (LightCore.Types) and so from EReadError: a caller that already catches EReadError for a cut-off file handles it too. }
  EChunkTooLarge= class(EStreamDataError);

  TLightStream= class(System.Classes.TBufferedFileStream)
   private
     FWrittenSinceSize: Boolean;                  // The write buffer may hold bytes that are not on disk yet. See GetSize
     CONST LisaMagicNumber: Cardinal= $6153694C;     // The LiSa string for "Light Saber'.
     CONST LisaMagicNumberOld: Cardinal= $4C695361;  // Backward compat: byte-swapped version used before 2026
     CONST FrozenPaddingSize = 64;                // NEVER-EVER MODIFY THIS CONSTANT! All files saved with this constant will not work anymore. Enough for 16 Integer variables.
     function readSignature: AnsiString;
     procedure checkSafetyLimit(Count: Cardinal);
   protected
     function GetSize: Int64; override;           // Keeps the read buffer
   public
     constructor CreateRead (CONST FileName: string; BufferSize: Integer = 1*MB);   // BufferSize also makes the parameter list differ from CreateWrite's (else W1029 in every unit that uses this class)
     constructor CreateWrite(CONST FileName: string);
     function  Write(const Buffer; Count: Longint): Longint; override;

     { Header }
     procedure WriteHeader (CONST Signature: AnsiString; Version: Word);
     function  ReadHeader  (CONST Signature: AnsiString; Version: Word): Boolean;  overload;
     function  ReadHeader  (CONST Signature: AnsiString): Word;                    overload;

     { Check point }
     procedure WriteCheckPoint(CONST s: AnsiString= '');
     procedure ReadCheckPointE(CONST s: AnsiString= '');     // Raises an exception
     function  ReadCheckPoint (CONST s: AnsiString= ''): Boolean;

     function  ReadEnter: Boolean;
     procedure WriteEnter;

     { Padding }
     procedure ReadPadding0           (Bytes: Integer= FrozenPaddingSize);    // Does not check them for validity
     procedure ReadPaddingValidation  (Bytes: Integer= FrozenPaddingSize);    // Raises an exception if the buffer does not contain the signature
     procedure WritePaddingValidation (Bytes: Integer= FrozenPaddingSize);    // Writes the SafetyPaddingStr string as padding, so ReadPaddingValidation can detect file corruption.
     procedure WritePadding0          (Bytes: Integer= FrozenPaddingSize);    // Writes zeroes as padding bytes.

     { Numeric }
     function  ReadBoolean : Boolean;
     function  ReadByte    : Byte;
     function  ReadCardinal: Cardinal;
     function  ReadDate    : TDateTime;                      // This is a DOUBLE
     function  ReadDouble  : Double;
     function  ReadInteger : Integer;
     function  ReadInt64   : Int64;
     function  ReadShortInt: ShortInt;
     function  ReadSingle  : Single;
     function  ReadSmallInt: Smallint;
     function  ReadUInt64  : UInt64;
     function  ReadWord    : Word;

     procedure WriteBoolean  (b: Boolean);
     procedure WriteByte     (b: Byte);
     procedure WriteCardinal (c: Cardinal);
     procedure WriteDate     (d: TDateTime);
     procedure WriteDouble   (d: Double);
     procedure WriteInt64    (i: Int64);
     procedure WriteInteger  (i: Integer);
     procedure WriteShortInt (s: ShortInt);
     procedure WriteSingle   (s: Single);
     procedure WriteSmallInt (s: SmallInt);
     procedure WriteUInt64   (i: UInt64);
     procedure WriteWord     (w: Word);

     { Complex structures }
     function  ReadRect: TRect;
     procedure WriteRect(Rect: TRect);

     function  ReadRectF: TRectF;
     procedure WriteRectF(Rect: TRectF);

     procedure ReadIntegers (out List: TIntegerArray);
     procedure WriteIntegers(const List: TIntegerArray);

     procedure ReadDoubles (out List: TDoubleArray);
     procedure WriteDoubles(const List: TDoubleArray);

     { Reverse read }
     function  RevReadCardinal: Cardinal;                                   { REVERSE READ - read 4 bytes and swap their position. For Motorola format. }
     function  RevReadInteger : Integer;
     function  RevReadWord    : Word;                                       { REVERSE READ - read 2 bytes and swap their position. For Motorola format. }

     { Unicode
        SafetyLimit (in bytes) rejects implausibly large length prefixes BEFORE allocating — defends against a corrupted 4-byte length that happens to fit within the actual file size (which CheckSafetyLimit's EOF check alone cannot catch).
        Default 1*KB matches sibling classes TLightFileStream / TCubicMemStream.
        Pass an explicit larger value when you legitimately read strings > 1 KB (e.g., LogLines messages, large text files).

        For the Cnt / Chars variants (ReadStringACnt, ReadStringCnt, ReadCharsA): the check is still `if Count > SafetyLimit then RAISE`.
        SafetyLimit is intentionally defensive, NOT auto-sized to Count.
        If you legitimately read a buffer larger than the default, pass an explicit SafetyLimit ≥ Count (e.g. ReadCharsA(N, N) when N is known-trusted, or ReadStringACnt(N, MaxYouEverExpect)).
        The two-arg form documents the intent at the call site instead of silently relaxing the ceiling. }
     procedure WriteString(CONST s: string);
     function  ReadString(SafetyLimit: Cardinal = 1*KB): string;  overload;

     { ANSI }
     procedure WriteStringA  (CONST s: AnsiString);
     function  TryReadStringA(Count: Cardinal): AnsiString;                                 { This is the relaxed version. It won't raise an error if there is not enough data (Len) to read }
     function  ReadStringACnt(Count: Cardinal; SafetyLimit: Cardinal = 1*KB): AnsiString;   { It will raise an error if there is not enough data (Len) to read }
     function  ReadStringA   (SafetyLimit: Cardinal = 1*KB): AnsiString;                    { It automatically detects the length of the string }

    { TSL }
     function  ReadStrings: TStringList;                       overload;
     procedure ReadStrings  (TSL: TStrings);                   overload;
     procedure WriteStrings (TSL: TStrings);

    { Chars }
     procedure WriteChars   (CONST s: AnsiString);             overload;
     procedure WriteChars   (CONST s: string);                 overload;
     function  ReadCharsA   (Count: Cardinal; SafetyLimit: Cardinal = 1*KB): AnsiString;
     function  ReadChars    (Count: Cardinal): string;

     { Strings without length }
     procedure PushString   (CONST s: string);
     function  ReadStringCnt(Count: Cardinal; SafetyLimit: Cardinal = 1*KB): string;     overload;     { Reads Count bytes of UTF-8 }

     { Raw }
     function  AsBytes: TBytes;
     function  AsString: AnsiString;

     procedure PushBytesCnt (CONST Buffer: TBytes);
     function  ReadByteChunk: TBytes;

     procedure PushAnsi (CONST s: AnsiString);
     procedure PushBytes(CONST Bytes: TBytes);
  end;



IMPLEMENTATION
USES
   LightCore.Binary, LightCore.AppData;


{--------------------------------------------------------------------------------------------------
   CTOR
--------------------------------------------------------------------------------------------------}
constructor TLightStream.CreateRead(CONST FileName: string; BufferSize: Integer = 1*MB);
begin
  { fmShareDenyWrite — let other handles READ the same file while ours is open.
    Without this, the default fmShareCompat acts as fmShareExclusive on Windows and any concurrent open (even a deny-none read) fails with ERROR_SHARING_VIOLATION.
    Real-world hit: lazy-loaded input files in LearnAssist (TChatPartEx.ReadBytesOnDemand) opens its own TFileStream on the same .LSN file that an outer TLightStream is still reading the metadata from.
    Writes are still blocked, so atomic-rename saves are unaffected. }
  inherited Create(FileName, fmOpenRead OR fmShareDenyWrite, BufferSize);
end;


constructor TLightStream.CreateWrite(CONST FileName: string);
begin
  inherited Create(FileName, fmOpenWrite OR fmCreate);
end;


{ The size of the stream, bytes not yet on disk included.
  The inherited GetSize moves to the end of the file and back, and TBufferedFileStream.Seek(soEnd) empties the read buffer.
  Every routine that checks a length against Size would then read the whole buffer from disk again for each string.
  So ask the operating system for the file size, and leave the buffer alone.
  It is asked each time, never remembered: SetSize or another program can change the file.
  FileSeek moves the file pointer of the handle. TBufferedFileStream does not rely on it: it seeks to its own position before each read and write of the file.
  After a write, the inherited GetSize runs once: it also writes the buffer to disk. }
function TLightStream.GetSize: Int64;
begin
  if FWrittenSinceSize then
    begin
      Result:= inherited GetSize;
      FWrittenSinceSize:= FALSE;
    end
  else
    Result:= FileSeek(Handle, Int64(0), soFromEnd);
end;


function TLightStream.Write(const Buffer; Count: Longint): Longint;
begin
  FWrittenSinceSize:= TRUE;
  Result:= inherited Write(Buffer, Count);
end;



{-------------------------------------------------------------------------------------------------------------
   HEADER FORMAT:

     4 bytes (Card): LiSa (always the same)
     4 bytes (Card): Length of the magic signature
       bytes (Ansi): Magic signature
     2 bytes (Word): File version number.

     ReadHeader checks three things:
       the magic number  - this is fixed for all files
       the signature
       the file version

--------------------------------------------------------------------------------------------------------------
     'L' = 0x4C
     'i' = 0x69
     'S' = 0x53
     'a' = 0x61
-------------------------------------------------------------------------------------------------------------}

procedure TLightStream.WriteHeader(CONST Signature: AnsiString; Version: Word);
begin
  Assert(Length(Signature) <= 64, 'The Signature cannot be larger the 64 chars!');
  WriteCardinal  (LisaMagicNumber);  // Write fixed magic no  "LiSa"
  WriteStringA   (Signature);
  WriteWord      (Version);
end;


{ Returns the version or 0 in case of error.
  Read errors (e.g. a file shorter than the header) are logged and return 0 instead of raising. }
function TLightStream.ReadHeader(CONST Signature: AnsiString): Word;
VAR
  MagicNo: Cardinal;
  FileSignature: AnsiString;
begin
  Assert(Signature > '', 'TLightStream - No signature provided!');

  // Read "LiSa" magic no
  TRY
    MagicNo:= ReadCardinal;
  EXCEPT
    on E: Exception DO
      begin
        AppDataCore.LogError('Cannot read magic number for: ' + String(Signature) + ' - ' + E.Message);
        EXIT(0);
      end;
  END;
  if (MagicNo <> LisaMagicNumber) AND (MagicNo <> LisaMagicNumberOld) then EXIT(0);

  // Read signature
  TRY
    FileSignature:= ReadSignature;
  EXCEPT
    on E: Exception DO
    begin
      AppDataCore.LogError('Cannot read stream signature for: ' + String(Signature) + ' - ' + E.Message);
      EXIT(0);
    end;
  END;
  if FileSignature = '' then
    begin
      AppDataCore.LogError('Cannot read file signature: ' + string(Signature));
      EXIT(0);
    end;
  if FileSignature <> Signature then
    begin
      AppDataCore.LogError('Signature mismatch: ' + string(Signature));
      EXIT(0);
    end;

  // Read the version number
  TRY
    Result:= ReadWord;
  EXCEPT
    on E: Exception DO
    begin
      AppDataCore.LogError('Cannot read stream version for: ' + String(Signature) + ' - ' + E.Message);
      EXIT(0);
    end;
  END;
end;


{ Returns True if signature & version number matches. }
function TLightStream.ReadHeader(CONST Signature: AnsiString; Version: Word): Boolean;
VAR FileVersion: Word;
begin
  Assert(Version> 0 , 'TLightStream - Version must be > 0!');

  FileVersion:= ReadHeader(Signature);
  Result:= (FileVersion > 0) AND (Version = FileVersion);
end;


{ A dedicated function to read the signature.
  A length above 64 or past the end of the file, which happens when we read random data (file corrupted or version changed), is logged and returns ''. }
function TLightStream.ReadSignature: AnsiString;
VAR Count: Cardinal;
begin
  // First, find out how many characters to read
  ReadBuffer(Count, SizeOf(Count));

  // Check size
  if Count > 64 then
    begin
      AppDataCore.LogError('ReadSignature: Signature larger than 64 bytes: '+ IntToStr(Count)+' bytes');
      EXIT('');
    end;

  // Enough data to read?
  if Count > Size- Position then
    begin
      AppDataCore.LogError('ReadSignature: Signature length > file size!');
      EXIT('');
    end;

  // Do the actual string reading
  Result:= ReadStringACnt(Count);
end;



{-------------------------------------------------------------------------------------------------------------
   Write a checkpoint into the stream.
   Used for debugging.
   Write this from time to time to your file so if you screwup, you check from time to time to see if you are still reading the correct data.
-------------------------------------------------------------------------------------------------------------}
CONST
   ctCheckPoint= '<*>Checkpoint<*>';


procedure TLightStream.ReadCheckPointE(CONST s: AnsiString= '');
begin
  if NOT ReadCheckPoint(s)
  then RAISE EStreamDataError.Create('Checkpoint failure! ' + CRLF + string(s));
end;

function TLightStream.ReadCheckPoint(CONST s: AnsiString= ''): Boolean;
begin
  Result:= ReadStringA = ctCheckPoint+ s;
end;

procedure TLightStream.WriteCheckPoint(CONST s: AnsiString= '');
begin
  WriteStringA(ctCheckPoint+ s);
end;




{--------------------------------------------------------------------------------------------------
   PADDING
   It is important to leave some space at the end of your file (aka padding bytes).
   If you later (as your program evolves) need to save extra data into your file, you use the padding bytes.
   This way you don't need to change your file format.
-------------------------------------------------------------------------------------------------------------}

procedure TLightStream.WritePadding0(Bytes: Integer= FrozenPaddingSize);
VAR b: TBytes;
begin
  if Bytes> 0 then
    begin
      SetLength(b, Bytes);
      FillChar (b[0], Bytes, #0);
      WriteBuffer(b[0], Bytes);
    end;
end;


{ Reads padding bytes. For backwards compatibility, does NOT validate the content.
  Use ReadPaddingValidation if you need validation.
  Padding past the end of the stream (a cut file) raises EStreamDataError, also in a Release build. }
procedure TLightStream.ReadPadding0(Bytes: Integer= FrozenPaddingSize);
VAR b: TBytes;
begin
  if Bytes> 0 then
    begin
      if Bytes > Size - Position
      then RAISE EStreamDataError.Create('ReadPadding0: '+ IntToStr(Bytes)+ ' bytes of padding, but only '+ IntToStr(Size - Position)+ ' are left in the stream');
      SetLength(b, Bytes);
      ReadBuffer(b[0], Bytes);
    end;
end;



CONST
  SafetyPaddingStr: AnsiString= '<##LightSaber - Pattern of exactly 64 bytes for safety check.##>';   //This string is exactly 64 chars long

{ Read/write a string as padding bytes.
  ReadPaddingValidation raises an exception if the padding does not match the SafetyPaddingStr string. Useful to detect file corruption. }
procedure TLightStream.WritePaddingValidation(Bytes: Integer= FrozenPaddingSize);
VAR
  b: TBytes;
  i, CheckPointSize: Integer;
begin
  SetLength(b, Bytes);
  CheckPointSize:= Length(SafetyPaddingStr);

  // Copy the string to the byte array (up to the available bytes or string length)
  for i := 0 to Min(Bytes, CheckPointSize) - 1
    do b[i] := Byte(SafetyPaddingStr[i + 1]);

  // Fill the rest of the buffer with zeros
  if Bytes > CheckPointSize
  then FillChar(b[CheckPointSize], Bytes - CheckPointSize, #0);

  WriteBuffer(b[0], Bytes);
end;


{ Reads padding bytes WITH validation. Raises EStreamDataError if the buffer does not contain the signature, or lies past the end of the stream (a cut file). }
procedure TLightStream.ReadPaddingValidation(Bytes: Integer= FrozenPaddingSize);
VAR
  b: TBytes;
  CheckPointSize: Integer;
  i: Integer;
  MinSize: Integer;
begin
  if Bytes > 0 then
  begin
    if Bytes > Size - Position
    then RAISE EStreamDataError.Create('ReadPaddingValidation: '+ IntToStr(Bytes)+ ' bytes of padding, but only '+ IntToStr(Size - Position)+ ' are left in the stream');

    SetLength(b, Bytes);
    ReadBuffer(b[0], Bytes);
    CheckPointSize:= Length(SafetyPaddingStr);

    // Check if the beginning of the buffer matches the string
    MinSize:= Min(CheckPointSize, Bytes);
    for i := 0 to MinSize- 1 do
        if b[i] <> Byte(SafetyPaddingStr[i + 1])
        then RAISE EStreamDataError.Create('Invalid checkpoint!!');
  end;
end;




{-----------
   ENTER
------------}
function TLightStream.ReadEnter: Boolean;   { Returns TRUE if the byte read is CR LF }
VAR Byte1, Byte2: Byte;
begin
  ReadBuffer(Byte1, 1);
  ReadBuffer(Byte2, 1);
  Result:= (Byte1= Byte(#13)) AND (Byte2= Byte(#10));
end;


procedure TLightStream.WriteEnter;
VAR
  Byte1, Byte2: Byte;
begin
  Byte1 := Byte(#13);  // CR
  Byte2 := Byte(#10);  // LF
  WriteBuffer(Byte1, 1);
  WriteBuffer(Byte2, 1);
end;




{--------------------------------------------------------------------------------------------------
   UNICODE STRINGS
--------------------------------------------------------------------------------------------------}
procedure TLightStream.WriteString(CONST s: string);
VAR
  Count: cardinal;
  UTF: UTF8String;
begin
  UTF := UTF8String(s);

  { Write length }
  Count := Length(UTF);
  WriteBuffer(Count, SizeOf(Count));

  { Write string }
  if Count > 0
  then WriteBuffer(UTF[1], Count);
end;


function TLightStream.ReadString(SafetyLimit: Cardinal = 1*KB): string;   { Works for both Delphi7 and Delphi UNICODE }
VAR
   Count: Cardinal;
   UTF: UTF8String;
begin
  ReadBuffer(Count, 4);                        { Read length }

  if Count > SafetyLimit
  then RAISE EStreamDataError.CreateFmt('String too large: %d bytes (SafetyLimit: %d)', [Count, SafetyLimit]);

  CheckSafetyLimit(Count);

  if Count > 0
  then
    begin
      SetLength(UTF, Count);                   { Read string }
      ReadBuffer(UTF[1], Count);
      Result:= string(UTF);
    end
  else
    Result:= '';
end;




{--------------------------------------------------------------------------------------------------
   CHARS
--------------------------------------------------------------------------------------------------}

{ Writes raw characters to file (no length prefix).
  Use when writing C-style strings or fixed-length character data. }
procedure TLightStream.WriteChars(CONST s: AnsiString);
begin
  if Length(s) > 0
  then WriteBuffer(s[1], Length(s));
end;


procedure TLightStream.WriteChars(CONST s: string);                     { Works for both Delphi7 and Delphi UNICODE }    // old name: WriteStringANoLen
VAR UTF: UTF8String;
begin
  UTF := UTF8String(s);
  if Length(UTF) > 0
  then WriteBuffer(UTF[1], Length(UTF));
end;


function TLightStream.ReadChars(Count: Cardinal): string;        { Works for both Delphi7 and Delphi UNICODE }
VAR UTF: UTF8String;
begin
  if Count < 1 then EXIT('');

  SetLength(UTF, Count);
  ReadBuffer(UTF[1], Count);
  Result:= string(UTF);
end;


{ Reads raw characters from file (without length prefix).
  Count specifies how many bytes to read.
  SafetyLimit prevents reading excessively large strings — defends against caller-supplied Count values inflated by upstream corruption.
  Pass an explicit larger value for legitimate bulk reads.
  Returns empty string if Count is 0.

  Used for reading C++ strings (the length of the string is not written to disk)  }
function TLightStream.ReadCharsA(Count: Cardinal; SafetyLimit: Cardinal = 1*KB): AnsiString;
begin
  if Count = 0 then EXIT('');

  if Count > SafetyLimit
  then RAISE EStreamDataError.CreateFmt('String too large: %d bytes (SafetyLimit: %d)', [Count, SafetyLimit]);

  CheckSafetyLimit(Count);
  SetLength(Result, Count);
  ReadBuffer(Result[1], Count);
 { Alternative:  Result:= Read(Pointer(s)^, Count)= Count;     <--- Don't use this! Ever. See explanation from A Buchez:   http://stackoverflow.com/questions/6411246/pointers-versus-s1 }
end;




{--------------------------------------------------------------------------------------------------
   STRING LIST
--------------------------------------------------------------------------------------------------}

procedure TLightStream.WriteStrings(TSL: TStrings);
begin
  Assert(TSL <> NIL, 'TLightStream.WriteStrings: TSL is nil');
  WriteString(TSL.Text);
end;


procedure TLightStream.ReadStrings(TSL: TStrings);
begin
  Assert(TSL <> NIL, 'TLightStream.ReadStrings: TSL is nil');
  { SafetyLimit = remaining stream bytes: a string list legitimately exceeds the 1 KB ReadString default (playlists, file lists).
    Anything that physically fits in the stream is accepted; corrupt counts beyond EOF still raise. }
  TSL.Text:= ReadString(Cardinal(Size - Position));
end;


{ Creates and returns a new TStringList populated from the stream.
  IMPORTANT: Caller is responsible for freeing the returned TStringList. }
function TLightStream.ReadStrings: TStringList;
begin
  Result:= TStringList.Create;
  try
    Result.Text:= ReadString(Cardinal(Size - Position));   // No 1 KB cap for string lists. See ReadStrings(TSL) above.
  except
    FreeAndNil(Result);
    raise;
  end;
end;




{--------------------------------------------------------------------------------------------------
   NUMBERS
--------------------------------------------------------------------------------------------------}

{ BOOLEAN }
procedure TLightStream.WriteBoolean(b: Boolean);
begin
  WriteBuffer(b, 1);
end;

function TLightStream.ReadBoolean: Boolean;
VAR b: byte;
begin
  ReadBuffer(b, 1);    { Valid values for a Boolean are 0 and 1. If you put a different value into a Boolean variable then future behaviour is undefined. You should read into a byte variable b and assign b <> 0 into the Boolean. Or sanitise by casting the byte to ByteBool. Or you may choose to validate the value read from the file and reject anything other than 0 and 1. http://stackoverflow.com/questions/28383736/cannot-read-boolean-value-with-tmemorystream }
  Result:= b <> 0;
end;




{ BYTE }
procedure TLightStream.WriteByte(b: Byte);
begin
  WriteBuffer(b, 1);
end;

function TLightStream.ReadByte: Byte;
begin
  ReadBuffer(Result, 1);
end;



{ SHORTINT - Signed 8-bit: -128..127 }
procedure TLightStream.WriteShortInt(s: ShortInt);
begin
  WriteBuffer(s, 1);
end;

function TLightStream.ReadShortInt: ShortInt;
begin
  ReadBuffer(Result, 1);
end;


{ SMALLINT - Signed 16-bit: -32768..32767 }
procedure TLightStream.WriteSmallInt(s: SmallInt);
begin
  WriteBuffer(s, 2);
end;

function TLightStream.ReadSmallInt: SmallInt;
begin
  ReadBuffer(Result, 2);
end;


{ WORD }
procedure TLightStream.WriteWord(w: Word);
begin
  WriteBuffer(w, 2);
end;

function TLightStream.ReadWord: Word;
begin
  ReadBuffer(Result, 2);
end;


{ CARDINAL }
procedure TLightStream.WriteCardinal(c: Cardinal);
begin
  WriteBuffer(c, 4);
end;

function TLightStream.ReadCardinal: Cardinal;    { Cardinal IS NOT a fundamental type BUT its size is 32 bits across 64-bit and 32-bit platforms.  }
begin
  ReadBuffer(Result, 4);
end;


{ INTEGER }
procedure TLightStream.WriteInteger(i: Integer);
begin
  WriteBuffer(i, 4);
end;

function TLightStream.ReadInteger: Integer;
begin
  ReadBuffer(Result, 4);
end;


{ INT64 }
procedure TLightStream.WriteInt64(i: Int64);
begin
  WriteBuffer(i, 8);
end;

function TLightStream.ReadInt64: Int64;
begin
 ReadBuffer(Result, 8);
end;


{ UINT64 - The size of UInt64 is 64 bits across all 64-bit and 32-bit platforms. }
procedure TLightStream.WriteUInt64(i: UInt64);
begin
  WriteBuffer(i, 8);
end;

function TLightStream.ReadUInt64: UInt64;
begin
  ReadBuffer(Result, 8);
end;




{--------------------------------------------------------------------------------------------------
   FLOATS
--------------------------------------------------------------------------------------------------}
{ SINGLE - 32-bit floating point }
function TLightStream.ReadSingle: Single;
begin
  ReadBuffer(Result, 4);
end;

procedure TLightStream.WriteSingle(s: Single);
begin
  WriteBuffer(s, 4);
end;


{ DOUBLE - 64-bit floating point }
function TLightStream.ReadDouble: Double;
begin
  ReadBuffer(Result, 8);
end;

procedure TLightStream.WriteDouble(d: Double);
begin
  WriteBuffer(d, 8);
end;




{ DATE }

function TLightStream.ReadDate: TDateTime;
begin
  ReadBuffer(Result, 8);
end;

procedure TLightStream.WriteDate(d: TDateTime);
begin
  WriteBuffer(d, 8);             { The size of Double is 8 bytes }
end;




{--------------------------------------------------------------------------------------------------
   COMPLEX STRUCTURES
--------------------------------------------------------------------------------------------------}
function TLightStream.ReadRect: TRect;
begin
  ReadBuffer(Result.Left  , 4);
  ReadBuffer(Result.Top   , 4);
  ReadBuffer(Result.Right , 4);
  ReadBuffer(Result.Bottom, 4);
end;

procedure TLightStream.WriteRect(Rect: TRect);
begin
  WriteBuffer(Rect.Left  , 4);
  WriteBuffer(Rect.Top   , 4);
  WriteBuffer(Rect.Right , 4);
  WriteBuffer(Rect.Bottom, 4);
end;



function TLightStream.ReadRectF: TRectF;
begin
  ReadBuffer(Result.Left  , 4);
  ReadBuffer(Result.Top   , 4);
  ReadBuffer(Result.Right , 4);
  ReadBuffer(Result.Bottom, 4);
end;

procedure TLightStream.WriteRectF(Rect: TRectF);
begin
  WriteBuffer(Rect.Left  , 4);
  WriteBuffer(Rect.Top   , 4);
  WriteBuffer(Rect.Right , 4);
  WriteBuffer(Rect.Bottom, 4);
end;



procedure TLightStream.ReadIntegers(out List: TIntegerArray);
VAR
  i: Integer;
  Count: Integer;
begin
  Count:= ReadInteger;
  // Reject corrupt counts (negative or past EOF) BEFORE SetLength allocates
  if (Count < 0) OR (Position + Int64(Count) * SizeOf(Integer) > Size)
  then RAISE EStreamDataError.CreateFmt('ReadIntegers: invalid count %d. File corrupted?', [Count]);
  SetLength(List, Count);
  for i:= 0 to High(List) DO
    List[i]:= ReadInteger;
end;

procedure TLightStream.WriteIntegers(const List: TIntegerArray);
VAR Int: Integer;
begin
  WriteInteger(Length(List));
  for Int in List DO
    WriteInteger(Int);
end;



procedure TLightStream.ReadDoubles(out List: TDoubleArray);
VAR
  i: Integer;
  Count: Integer;
begin
  Count:= ReadInteger;
  // Reject corrupt counts (negative or past EOF) BEFORE SetLength allocates
  if (Count < 0) OR (Position + Int64(Count) * SizeOf(Double) > Size)
  then RAISE EStreamDataError.CreateFmt('ReadDoubles: invalid count %d. File corrupted?', [Count]);
  SetLength(List, Count);
  for i:= 0 to High(List) DO
    List[i]:= ReadDouble;
end;

procedure TLightStream.WriteDoubles(const List: TDoubleArray);
VAR Dbl: Double;
begin
  WriteInteger(Length(List));
  for Dbl in List DO
    WriteDouble(Dbl);
end;




{--------------------------------------------------------------------------------------------------
   READ MACINTOSH
--------------------------------------------------------------------------------------------------}
{ REVERSE READ - read 4 bytes and swap their position
  LongWord = Cardinal }
function TLightStream.RevReadCardinal: Cardinal;    // Old name: RevReadLongWord
begin
  Result:= ReadMotorolaCardinal(Self);
end;


function TLightStream.RevReadInteger: Integer;
begin
  ReadBuffer(Result, 4);
  SwapInt(Result);
end;


function TLightStream.RevReadWord: Word; { REVERSE READ - read 2 bytes and swap their position }
begin
  Result:= ReadMotorolaWord(Self);
end;




{--------------------------------------------------------------------------------------------------
   RAW DATA
---------------------------------------------------------------------------------------------------
   Read/write raw data to file.
--------------------------------------------------------------------------------------------------}

{ Writes the string to file but does not write its length.
  In most cases you will want to use WriteString instead of PushString. }             { Used in cmEncodeMime.pas }
procedure TLightStream.PushString(CONST s: string);    //  old name: WriteStringNoLen
VAR UTF: UTF8String;
begin
  UTF := UTF8String(s);
  if Length(UTF) > 0
  then WriteBuffer(UTF[1], Length(UTF));
end;


{ Write raw AnsiString data to file. The length is NOT written! }
procedure TLightStream.PushAnsi(CONST s: AnsiString);
begin
  if Length(s) > 0
  then WriteBuffer(s[1], Length(s));
end;


{ Read the raw content of the file and return it as string (for debugging).
  This reads raw bytes, not a length-prefixed string. Use ReadStringA for that. }
function TLightStream.AsString: AnsiString;
begin
  if Size = 0 then RAISE Exception.Create('TLightStream is empty!');
  Position:= 0;
  Result:= ReadCharsA(Size, Size);   // Pass Size also as SafetyLimit, otherwise the 1 KB default rejects any stream > 1 KB. Same as the sibling classes.
end;


function TLightStream.ReadStringACnt(Count: Cardinal; SafetyLimit: Cardinal = 1*KB): AnsiString;  { We need to specify the length of the string }
VAR TotalBytes: Cardinal;
begin
  if Count > SafetyLimit
  then RAISE EStreamDataError.CreateFmt('String too large: %d bytes (SafetyLimit: %d)', [Count, SafetyLimit]);

  CheckSafetyLimit(Count);

  if Count > 0
  then
    begin
     SetLength(Result, Count);
     TotalBytes:= Read(Result[1], Count);

     if TotalBytes= 0
     then Result:= ''
     else
       if TotalBytes < Count                                               { If there is not enough data to read... }
       then SetLength(Result, TotalBytes);                               { ...set the buffer to whater I was able to read }
    end
  else Result:= '';
end;


{ Returns the content of the ENTIRE stream as a byte array.
  Returns empty array if stream is empty. }
function TLightStream.AsBytes: TBytes;
begin
  Position:= 0;
  SetLength(Result, Size);
  if Size > 0
  then ReadBuffer(Result[0], Size);
end;


{ TBYTES }
procedure TLightStream.PushBytes(CONST Bytes: TBytes);
begin
  Assert(Length(Bytes) > 0, 'Buffer is zero!!');
  WriteBuffer(Bytes[0], Length(Bytes));
end;


{ Writes "Buffer" in the stream, at the current pos. The amount of data to be stored is also written down to the stream. }
procedure TLightStream.PushBytesCnt(CONST Buffer: TBytes); // old name: WriteBytes
begin
  Assert(Length(Buffer) > 0, 'Buffer is zero!');
  WriteCardinal(Length(Buffer));
  PushBytes(Buffer);
end;


{ Reads a chunk of data from the current pos of the stream. The amount of data to read is also retrieved from the stream.
  The count is checked against the bytes left BEFORE the allocation: a damaged prefix can ask for up to 4 GB. }
function TLightStream.ReadByteChunk: TBytes;
VAR Count: Cardinal;
begin
  Count:= ReadCardinal;
  if Count > Size - Position
  then RAISE EChunkTooLarge.Create('ReadByteChunk: the chunk claims '+ IntToStr(Count)+ ' bytes, but only '+ IntToStr(Size - Position)+ ' are left in the stream');

  if Count > 0 then
  begin
    SetLength(Result, Count);
    ReadBuffer(Result[0], Count);
  end
  else
    SetLength(Result, 0);
end;




{--------------------------------------------------------------------------------------------------
   ANSI STRINGS
--------------------------------------------------------------------------------------------------}
procedure TLightStream.WriteStringA(CONST s: AnsiString);
VAR Count: Cardinal;
begin
  Count:= Length(s);
  WriteBuffer(Count, SizeOf(Count));
  if Count > 0                                                            { This makes sure 's' is not empty. Else I will get a RangeCheckError at runtime }
  then WriteBuffer(s[1], Count);
end;


{ Reads an AnsiString with length prefix (written by WriteStringA).
  SafetyLimit prevents reading excessively large strings. }
function TLightStream.ReadStringA(SafetyLimit: Cardinal = 1*KB): AnsiString;
VAR Count: Cardinal;
begin
  ReadBuffer(Count, SizeOf(Count));  { First, find out how many characters to read }

  if Count > SafetyLimit
  then RAISE EStreamDataError.CreateFmt('String too large: %d bytes (SafetyLimit: %d)', [Count, SafetyLimit]);

  CheckSafetyLimit(Count);

  if Count > 0
  then
    begin
      SetLength(Result, Count);
      ReadBuffer(Result[1], Count);
    end
  else
    Result:= '';
end;


{ Reads a string when its size is known externally (no length prefix in stream).
  This is the relaxed/safe version - won't raise error if insufficient data.
  Returns whatever could be read (may be shorter than Count). }
function TLightStream.TryReadStringA(Count: Cardinal): AnsiString;
VAR
  ReadBytes: Cardinal;
  AvailableBytes: Int64;
begin
 if Count = 0 then EXIT('');

 // Limit Count to available data
  AvailableBytes:= Size - Position;
 if Count > Cardinal(AvailableBytes)
 then Count:= Cardinal(AvailableBytes);

 if Count = 0 then EXIT('');

  SetLength(Result, Count);
  ReadBytes:= Read(Result[1], Count);
  if ReadBytes <> Count
  then SetLength(Result, ReadBytes);
end;


{ Read a string from file. The length of the string will be provided from outside. }
function TLightStream.ReadStringCnt(Count: Cardinal; SafetyLimit: Cardinal = 1*KB): string;
VAR UTF: UTF8String;
begin
 if Count > 0
 then
   begin
     if Count > SafetyLimit
     then RAISE EStreamDataError.CreateFmt('String too large: %d bytes (SafetyLimit: %d)', [Count, SafetyLimit]);

     CheckSafetyLimit(Count);

     SetLength(UTF, Count);
     ReadBuffer(UTF[1], Count);
     Result:= string(UTF);
   end
 else
   Result:= '';
end;






procedure TLightStream.CheckSafetyLimit(Count: Cardinal);
begin
  if (Count+ Position > Size)
  then RAISE EStreamDataError.Create('String too large. Trying to read: '+ IntToStr(Count)+ ' bytes');
end;


end.



