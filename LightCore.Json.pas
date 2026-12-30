UNIT LightCore.Json;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
  Two helpers over System.JSON, for data that another program wrote and that may be damaged.

  1. Safe accessors: JsonStr, JsonInt, JsonObj...
     They read one field of a TJSONObject and never raise.
     A missing key, a JSON null, a value of the wrong type and an object that is NIL all give the default value.
     So calls can be nested: JsonInt(JsonObj(JsonObj(Root, 'message'), 'usage'), 'count')
     The key is case-sensitive. When a key appears twice, the first one counts (TJSONObject.GetValue).

  2. TJsonlReader: reads a JSONL file (one JSON object per line, UTF-8, https://jsonlines.org).
     - The file is opened shared, so it can be read while another program writes it.
     - A line that is not a complete JSON object is skipped. One invalid byte costs only its own line.
     - A file that cannot be opened or read raises nothing: the result is jrFailed and LastError holds the reason.
     - ReadNew remembers where it stopped, so the next call reads only the lines that were added since.
     - The callback can stop the read, and OnCancel can stop it from outside.
     An exception raised by the caller's own callback is not caught.

     The lines are parsed directly from their bytes. TStreamReader is not used: it decodes a whole block at once,
     and one invalid byte in the block makes it raise EEncodingError, which loses the rest of the file.

  Example:
     Reader:= TJsonlReader.Create;
     TRY
       if Reader.ReadAll(FileName,
            procedure(Root: TJSONObject; var Stop: Boolean)
            begin
              Memo.Lines.Add(JsonStr(Root, 'name'));
            end) = jrFailed
       then AppDataCore.LogWarn(Reader.LastError);
     FINALLY
       FreeAndNil(Reader);
     END;

  Nothing here writes to a log or shows a dialog.
  Tester: c:\Projects\LightSaber\UnitTesting\Test.LightCore.Json.pas
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, System.JSON;


{ ACCESSORS }

{ NIL when Text is not one complete JSON object. The caller frees the result. }
function ParseJsonObject(CONST Text: string): TJSONObject;

{ How deep the objects and arrays of a JSON text lie in each other: 0 for a plain number, 1 for [5], 2 for [[5]].
  System.JSON calls itself for each level, so a hostile text with very many levels can fill the stack: ask this before you parse a text from a stranger.
  It only counts brackets outside strings, it does not check the JSON. }
function JsonDepth(CONST Text: string): Integer;

{ The result belongs to Obj: do not free it. }
function JsonObj  (Obj: TJSONObject; CONST Key: string): TJSONObject;
function JsonArr  (Obj: TJSONObject; CONST Key: string): TJSONArray;

{ A number gives its digits as they stand in the text, a boolean gives 'true' or 'false'. }
function JsonStr  (Obj: TJSONObject; CONST Key: string; CONST Default: string= ''): string;
function JsonBool (Obj: TJSONObject; CONST Key: string; Default: Boolean= FALSE): Boolean;

{ Only a JSON number written as a whole number: 5.0, 1e3 and "5" give the default, and so does a number that does not fit. }
function JsonInt  (Obj: TJSONObject; CONST Key: string; Default: Integer= 0): Integer;
function JsonInt64(Obj: TJSONObject; CONST Key: string; Default: Int64= 0): Int64;
function JsonFloat(Obj: TJSONObject; CONST Key: string; CONST Default: Double= 0): Double;

{ For a caller that must tell "absent" from "zero". Value is 0 when the result is FALSE.
  AcceptText: a string that holds the number ("5") counts too. }
function TryJsonInt64(Obj: TJSONObject; CONST Key: string; OUT Value: Int64;  AcceptText: Boolean= FALSE): Boolean;
function TryJsonFloat(Obj: TJSONObject; CONST Key: string; OUT Value: Double; AcceptText: Boolean= FALSE): Boolean;



{ JSONL FILES }

TYPE
  TJsonlRead = (jrUnchanged,    // ReadNew only: same size and write time as last time, nothing was read
                jrAppended,     // ReadNew only: read on from where the previous call stopped
                jrFromStart,    // ReadNew: read from the first byte. ReadAll: always, when the file could be opened
                jrFailed);      // could not be opened. See LastError

  { Where ReadNew stopped in ONE file. Start with Default(TJsonlCursor). It holds no pointer, so it can be saved to disk. }
  TJsonlCursor = record
    Size        : Int64;        // file size at the last read
    WriteStamp  : Int64;        // last-write time at the last read (raw FILETIME on Windows)
    EndOffset   : Int64;        // the bytes already handled: always the end of a line
    Unterminated: Boolean;      // the last handled line had no line feed, it was the end of the file
  end;

  { Root is freed after the call. Set Stop to TRUE to end the read after this line. }
  TJsonlObjectProc = reference to procedure(Root: TJSONObject; VAR Stop: Boolean);

  { Sees the raw bytes of a line, Buf[Start] to Buf[Start+Len-1], before it is parsed }
  TJsonlBytesFunc  = reference to function(CONST Buf: TBytes; Start, Len: Integer): Boolean;
  TJsonlCancelFunc = reference to function: Boolean;

  { One instance can read many files, one after the other: it keeps its buffer.
    Not thread safe: use one instance per thread. }
  TJsonlReader = class
  private type
    TLineResult = (lrSkipped, lrObject, lrBroken);
    THooks = record
      OnObject: TJsonlObjectProc;
      Filter  : TJsonlBytesFunc;
      FastLine: TJsonlBytesFunc;
      MaxLines: Integer;
      SkipFirstLine: Boolean;
    end;
  private
    FBuf : TBytes;
    FBusy: Boolean;
    function  openFile(CONST FilePath: string; OUT Stream: TFileStream; OUT Size: Int64): Boolean;
    function  handleLine(Start, Len: Integer; CONST Hooks: THooks; VAR Stop: Boolean): TLineResult;
    procedure readLines(Stream: TStream; Size: Int64; CONST Hooks: THooks; VAR Cursor: TJsonlCursor);
    procedure enter(CONST OnObject: TJsonlObjectProc);
  public
    OnCancel    : TJsonlCancelFunc;   // asked before each block of at most 1 MB. TRUE ends the read
    MaxLineBytes: Integer;            // a longer line counts as broken. It limits the memory that a damaged file without line feeds can take

    { About the last call }
    LastError   : string;             // why the file could not be opened, or was not read to its end. Empty when all went well
    StoppedEarly: Boolean;            // Stop, OnCancel or MaxLines ended the read before the end of the file

    { Totals of all calls }
    BrokenLines : Integer;            // lines with a line end that are not a JSON object. An empty line is not counted
    BytesRead   : Int64;
    FilesOpened : Integer;            // ReadNew does not open an unchanged file

    constructor Create;

    { Reads the file from its first line.
      MaxLines  > 0: only the first MaxLines lines, the empty and the broken ones included.
      TailBytes > 0: only the lines that start in the last TailBytes bytes of the file. }
    function ReadAll(CONST FilePath: string; CONST OnObject: TJsonlObjectProc; MaxLines: Integer= 0; TailBytes: Int64= 0): TJsonlRead;

    { Reads the lines that were added since Cursor was last moved.
      The file is read again from the start when it is not a pure append: it shrank, or it was rewritten.
        OnRestart : called before the first line of a read from the start. The caller drops what it had for this file.
        Filter    : FALSE skips the line without parsing it.
        FastLine  : reads a line straight from its bytes. TRUE: the line IS a complete JSON object and was handled.
                    FALSE: the line goes to System.JSON and then to OnObject.
      A last line without a line feed is handled only when it is a complete object. Otherwise it is still being written, and the next call reads it again.
      A read that ended early leaves Cursor behind the last handled line: the next call goes on from there. }
    function ReadNew(CONST FilePath: string; VAR Cursor: TJsonlCursor; CONST OnObject: TJsonlObjectProc; CONST OnRestart: TProc= NIL;
                     CONST Filter: TJsonlBytesFunc= NIL; CONST FastLine: TJsonlBytesFunc= NIL): TJsonlRead;
  end;


IMPLEMENTATION

USES
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  System.Math,
  LightCore.IO;

CONST
  READ_CHUNK         = 1024 * 1024;       // first size of the buffer. It doubles for a longer line
  HEAD_CHUNK         = 64 * 1024;         // first read when only the first lines are wanted
  DEF_MAX_LINE_BYTES = 64 * 1024 * 1024;
  LF = 10;
  CR = 13;



{-------------------------------------------------------------------------------------------------------------
   ACCESSORS
-------------------------------------------------------------------------------------------------------------}

function ParseJsonObject(CONST Text: string): TJSONObject;
VAR Value: TJSONValue;
begin
  Result:= NIL;
  Value:= TJSONValue.ParseJSONValue(Text);
  if Value is TJSONObject
  then Result:= TJSONObject(Value)
  else FreeAndNil(Value);
end;


function JsonDepth(CONST Text: string): Integer;
VAR
  i, Depth: Integer;
  InText: Boolean;
begin
  Result:= 0;
  Depth := 0;
  InText:= FALSE;
  i:= 1;
  while i <= Length(Text) do
   begin
    case Text[i] of
      '"': InText:= NOT InText;
      '\': if InText then Inc(i);                 { The next character is escaped: it can be a quote }
      '[', '{': if NOT InText then Inc(Depth);
      ']', '}': if NOT InText then Dec(Depth);
    end;
    if Depth > Result
    then Result:= Depth;
    Inc(i);
   end;
end;


{ NIL for a missing key and for a JSON null }
function getValue(Obj: TJSONObject; CONST Key: string): TJSONValue;
begin
  if Obj = NIL then EXIT(NIL);
  Result:= Obj.GetValue(Key);
  if Result is TJSONNull
  then Result:= NIL;
end;


function JsonObj(Obj: TJSONObject; CONST Key: string): TJSONObject;
VAR Value: TJSONValue;
begin
  Value:= getValue(Obj, Key);
  if Value is TJSONObject
  then Result:= TJSONObject(Value)
  else Result:= NIL;
end;


function JsonArr(Obj: TJSONObject; CONST Key: string): TJSONArray;
VAR Value: TJSONValue;
begin
  Value:= getValue(Obj, Key);
  if Value is TJSONArray
  then Result:= TJSONArray(Value)
  else Result:= NIL;
end;


function JsonStr(Obj: TJSONObject; CONST Key: string; CONST Default: string= ''): string;
VAR Value: TJSONValue;
begin
  Value:= getValue(Obj, Key);
  if (Value is TJSONString)
  OR (Value is TJSONNumber)      // TJSONNumber does not descend from TJSONString
  OR (Value is TJSONBool)
  then Result:= Value.Value
  else Result:= Default;
end;


function JsonBool(Obj: TJSONObject; CONST Key: string; Default: Boolean= FALSE): Boolean;
VAR Value: TJSONValue;
begin
  Value:= getValue(Obj, Key);
  if Value is TJSONBool
  then Result:= TJSONBool(Value).AsBoolean
  else Result:= Default;
end;


{ TJSONNumber.AsInt and AsDouble are not used: they raise on a number that does not fit. }
function getNumberText(Obj: TJSONObject; CONST Key: string; AcceptText: Boolean): string;
VAR Value: TJSONValue;
begin
  Value:= getValue(Obj, Key);
  if (Value is TJSONNumber)
  OR (AcceptText AND (Value is TJSONString))
  then Result:= Value.Value
  else Result:= '';
end;


function JsonInt(Obj: TJSONObject; CONST Key: string; Default: Integer= 0): Integer;
begin
  if NOT TryStrToInt(getNumberText(Obj, Key, FALSE), Result)
  then Result:= Default;
end;


function JsonInt64(Obj: TJSONObject; CONST Key: string; Default: Int64= 0): Int64;
begin
  if NOT TryJsonInt64(Obj, Key, Result)
  then Result:= Default;
end;


function JsonFloat(Obj: TJSONObject; CONST Key: string; CONST Default: Double= 0): Double;
begin
  if NOT TryJsonFloat(Obj, Key, Result)
  then Result:= Default;
end;


function TryJsonInt64(Obj: TJSONObject; CONST Key: string; OUT Value: Int64; AcceptText: Boolean= FALSE): Boolean;
begin
  Result:= TryStrToInt64(getNumberText(Obj, Key, AcceptText), Value);
  if NOT Result
  then Value:= 0;
end;


function TryJsonFloat(Obj: TJSONObject; CONST Key: string; OUT Value: Double; AcceptText: Boolean= FALSE): Boolean;
begin
  Result:= TryJsonToFloat(getNumberText(Obj, Key, AcceptText), Value);
  if NOT Result
  then Value:= 0;
end;



{-------------------------------------------------------------------------------------------------------------
   FILE STAMP
-------------------------------------------------------------------------------------------------------------}

{$IFDEF MSWINDOWS}
function fileTimeToInt64(CONST FileTime: TFileTime): Int64;
begin
  Result:= (Int64(FileTime.dwHighDateTime) SHL 32) OR FileTime.dwLowDateTime;
end;
{$ENDIF}


{ The last-write time. 0 when the system does not tell it. }
function getWriteStamp(Stream: TFileStream; CONST FilePath: string): Int64;
{$IFDEF MSWINDOWS}
VAR FileTime: TFileTime;
begin
  if GetFileTime(Stream.Handle, NIL, NIL, @FileTime)
  then Result:= fileTimeToInt64(FileTime)
  else Result:= 0;
end;
{$ELSE}
VAR FileTime: TDateTime;
begin
  if FileAge(FilePath, FileTime)
  then Result:= Round(FileTime * MSecsPerDay)
  else Result:= 0;
end;
{$ENDIF}


{ TRUE when the size and the last-write time still equal the cursor, asked without opening the file: an open is much slower.
  FALSE also when the system does not answer: the caller then opens the file. }
function isUnchanged(CONST FilePath: string; CONST Cursor: TJsonlCursor): Boolean;
{$IFDEF MSWINDOWS}
VAR Data: TWin32FileAttributeData;
begin
  Result:= GetFileAttributesEx(PChar(ExtendedLengthPath(FilePath)), GetFileExInfoStandard, @Data)
       AND (((Int64(Data.nFileSizeHigh) SHL 32) OR Data.nFileSizeLow) = Cursor.Size)
       AND (fileTimeToInt64(Data.ftLastWriteTime) = Cursor.WriteStamp);
end;
{$ELSE}
begin
  Result:= FALSE;
end;
{$ENDIF}



{-------------------------------------------------------------------------------------------------------------
   TJsonlReader
-------------------------------------------------------------------------------------------------------------}

constructor TJsonlReader.Create;
begin
  inherited Create;
  MaxLineBytes:= DEF_MAX_LINE_BYTES;
end;


{ A callback that calls the same reader would overwrite the buffer whose lines are being handled }
procedure TJsonlReader.enter(CONST OnObject: TJsonlObjectProc);
begin
  if NOT Assigned(OnObject)
  then raise EArgumentNilException.Create('TJsonlReader: OnObject is missing');
  if FBusy
  then raise EInvalidOpException.Create('TJsonlReader: this reader is already reading a file. Use a second reader.');
  FBusy:= TRUE;
  LastError:= '';
  StoppedEarly:= FALSE;
end;


function TJsonlReader.openFile(CONST FilePath: string; OUT Stream: TFileStream; OUT Size: Int64): Boolean;
begin
  Result:= FALSE;
  Stream:= NIL;
  Size:= 0;
  TRY
    Stream:= TFileStream.Create(ExtendedLengthPath(FilePath), fmOpenRead or fmShareDenyNone);
    Inc(FilesOpened);
    Size:= Stream.Size;      // From the handle, so it is current even while another program writes the file
    Result:= TRUE;
  EXCEPT
    on E: Exception do
      begin
        FreeAndNil(Stream);
        if NOT ((E is EStreamError) OR (E is EInOutError) OR (E is EOSError))      // EFOpenError is an EStreamError
        then raise;
        LastError:= 'Cannot open '+ FilePath+ ' - '+ E.Message;
      end;
  END;
end;


{ Visits every byte of the file. The range and overflow checks of a Debug build make reading without parsing about two times slower, so they are off here.
  Safe: readLines passes only positions from 0 to BufLen, and BufLen never exceeds Length(FBuf). }
{$IFOPT R+} {$DEFINE JSON_RANGECHECKS_WERE_ON}    {$R-} {$ENDIF}
{$IFOPT Q+} {$DEFINE JSON_OVERFLOWCHECKS_WERE_ON} {$Q-} {$ENDIF}
function findLineFeed(CONST Buf: TBytes; From, ToExcl: Integer): Integer;
VAR i: Integer;
begin
  for i:= From to ToExcl- 1 do
    if Buf[i] = LF then EXIT(i);
  Result:= -1;
end;
{$IFDEF JSON_RANGECHECKS_WERE_ON}    {$R+} {$UNDEF JSON_RANGECHECKS_WERE_ON}    {$ENDIF}
{$IFDEF JSON_OVERFLOWCHECKS_WERE_ON} {$Q+} {$UNDEF JSON_OVERFLOWCHECKS_WERE_ON} {$ENDIF}


function TJsonlReader.handleLine(Start, Len: Integer; CONST Hooks: THooks; VAR Stop: Boolean): TLineResult;
VAR Value: TJSONValue;
begin
  if (Len > 0) AND (FBuf[Start+ Len- 1] = CR)
  then Dec(Len);
  if Len = 0 then EXIT(lrSkipped);
  if Len > MaxLineBytes then EXIT(lrBroken);

  if Assigned(Hooks.Filter)   AND NOT Hooks.Filter(FBuf, Start, Len) then EXIT(lrSkipped);
  if Assigned(Hooks.FastLine) AND Hooks.FastLine(FBuf, Start, Len)   then EXIT(lrObject);

  { The parameter ALength of ParseJSONValue is the END offset, not a length (System.JSON.pas, TJSONByteReader.Init).
    ParseJSONValue returns NIL on bad JSON and on invalid UTF-8. }
  Value:= TJSONValue.ParseJSONValue(FBuf, Start, Start+ Len, [TJSONValue.TJSONParseOption.IsUTF8]);
  TRY
    if NOT (Value is TJSONObject) then EXIT(lrBroken);
    Hooks.OnObject(TJSONObject(Value), Stop);
    Result:= lrObject;
  FINALLY
    FreeAndNil(Value);
  END;
end;


{ Handles the lines from Cursor.EndOffset to Size and moves Cursor }
procedure TJsonlReader.readLines(Stream: TStream; Size: Int64; CONST Hooks: THooks; VAR Cursor: TJsonlCursor);
VAR
  ReadPos  : Int64;       // file offset of FBuf[0]
  BufLen   : Integer;     // valid bytes in FBuf
  ScanFrom : Integer;     // the bytes of FBuf below this were already searched for a line feed
  LineStart: Integer;
  LineEnd  : Integer;
  Chunk    : Integer;
  Got      : Integer;
  LineCount: Integer;
  Partial  : Boolean;     // drop everything up to the next line feed: the read began inside a line
  TooLong  : Boolean;     // drop everything up to the next line feed: the line passed MaxLineBytes
  Stop     : Boolean;
begin
  ReadPos  := Cursor.EndOffset;
  BufLen   := 0;
  ScanFrom := 0;
  LineCount:= 0;
  Partial  := Hooks.SkipFirstLine;
  TooLong  := FALSE;
  Stop     := FALSE;
  if Hooks.MaxLines > 0
  then Chunk:= HEAD_CHUNK
  else Chunk:= READ_CHUNK;
  if Length(FBuf) = 0
  then SetLength(FBuf, READ_CHUNK);

  Stream.Position:= ReadPos;
  WHILE NOT Stop AND (ReadPos+ BufLen < Size) DO
   begin
     if Assigned(OnCancel) AND OnCancel() then
      begin
        Stop:= TRUE;
        Break;
      end;

     { # Read the next block behind the incomplete line that is in the buffer }
     if BufLen > MaxLineBytes then TooLong:= TRUE;
     if TooLong OR Partial then
      begin
        Inc(ReadPos, BufLen);
        BufLen  := 0;
        ScanFrom:= 0;
      end;
     if BufLen = Length(FBuf)
     then SetLength(FBuf, 2 * Length(FBuf));
     Got:= Stream.Read(FBuf[BufLen], Integer(Min(Int64(Min(Chunk, Length(FBuf)- BufLen)), Size- (ReadPos+ BufLen))));
     if Got <= 0 then
      begin
        LastError:= 'Read stopped at byte '+ IntToStr(ReadPos+ BufLen)+ ' of '+ IntToStr(Size)+ ': the file became shorter, or a part of it is locked';
        Break;
      end;
     Inc(BufLen, Got);
     Inc(BytesRead, Got);
     Chunk:= Max(Chunk, Length(FBuf));

     { # Handle the complete lines }
     LineStart:= 0;
     LineEnd:= findLineFeed(FBuf, ScanFrom, BufLen);
     while LineEnd >= 0 do
      begin
        if Partial
        then Partial:= FALSE
        else
          begin
            if TooLong
            OR (handleLine(LineStart, LineEnd- LineStart, Hooks, Stop) = lrBroken)
            then Inc(BrokenLines);
            TooLong:= FALSE;
            Inc(LineCount);
          end;

        LineStart:= LineEnd+ 1;
        Cursor.EndOffset   := ReadPos+ LineStart;
        Cursor.Unterminated:= FALSE;
        if LineCount = Hooks.MaxLines
        then Stop:= Stop OR (Hooks.MaxLines > 0);
        if Stop then Break;
        LineEnd:= findLineFeed(FBuf, LineStart, BufLen);
      end;

     { # Keep only the incomplete line at the end of the buffer }
     if LineStart > 0 then
      begin
        if BufLen > LineStart
        then Move(FBuf[LineStart], FBuf[0], BufLen- LineStart);
        Dec(BufLen, LineStart);
        Inc(ReadPos, LineStart);
      end;
     ScanFrom:= BufLen;
   end;

  { # Last line without a line feed }
  if NOT Stop AND NOT Partial AND NOT TooLong
  AND (BufLen > 0) AND (ReadPos+ BufLen = Size)
  AND (handleLine(0, BufLen, Hooks, Stop) = lrObject) then
   begin
     Cursor.EndOffset   := Size;
     Cursor.Unterminated:= TRUE;
   end;

  StoppedEarly:= Stop AND (Cursor.EndOffset < Size);
  if StoppedEarly
  then Cursor.Size:= Cursor.EndOffset      // The file is longer than that, so the next ReadNew goes on from here
  else Cursor.Size:= ReadPos+ BufLen;
end;


function TJsonlReader.ReadAll(CONST FilePath: string; CONST OnObject: TJsonlObjectProc; MaxLines: Integer= 0; TailBytes: Int64= 0): TJsonlRead;
VAR
  Stream: TFileStream;
  Size  : Int64;
  Hooks : THooks;
  Cursor: TJsonlCursor;
begin
  enter(OnObject);
  TRY
    if NOT openFile(FilePath, Stream, Size) then EXIT(jrFailed);
    TRY
      Hooks := Default(THooks);
      Cursor:= Default(TJsonlCursor);
      Hooks.OnObject:= OnObject;
      Hooks.MaxLines:= MaxLines;
      if (TailBytes > 0) AND (TailBytes < Size) then
       begin
         Cursor.EndOffset:= Size- TailBytes- 1;      // One byte earlier: when that byte is a line feed, the line behind it is whole and is kept
         Hooks.SkipFirstLine:= TRUE;
       end;
      readLines(Stream, Size, Hooks, Cursor);
      Result:= jrFromStart;
    FINALLY
      FreeAndNil(Stream);
    END;
  FINALLY
    FBusy:= FALSE;
  END;
end;


function TJsonlReader.ReadNew(CONST FilePath: string; VAR Cursor: TJsonlCursor; CONST OnObject: TJsonlObjectProc; CONST OnRestart: TProc= NIL;
                              CONST Filter: TJsonlBytesFunc= NIL; CONST FastLine: TJsonlBytesFunc= NIL): TJsonlRead;
VAR
  Stream: TFileStream;
  Size  : Int64;
  Stamp : Int64;
  Hooks : THooks;
  Last  : Byte;
  Intact: Boolean;
begin
  enter(OnObject);
  TRY
    if (Cursor.Size > 0) AND isUnchanged(FilePath, Cursor) then EXIT(jrUnchanged);
    if NOT openFile(FilePath, Stream, Size) then EXIT(jrFailed);
    TRY
      Stamp:= getWriteStamp(Stream, FilePath);
      if (Size = Cursor.Size) AND (Stamp = Cursor.WriteStamp) then EXIT(jrUnchanged);

      { # Where to start
        Go on only when the file grew and a line still ends where the last handled line ended. }
      Intact:= (Size > Cursor.Size) AND (Cursor.EndOffset > 0) AND (Cursor.EndOffset <= Cursor.Size);
      if Intact then
       begin
         if Cursor.Unterminated
         then Stream.Position:= Cursor.EndOffset          // the line end that was missing must be there now
         else Stream.Position:= Cursor.EndOffset- 1;
         Intact:= (Stream.Read(Last, 1) = 1)
              AND ((Last = LF) OR (Cursor.Unterminated AND (Last = CR)));
       end;

      if Intact
      then Result:= jrAppended
      else
        begin
          Result:= jrFromStart;
          Cursor:= Default(TJsonlCursor);
          if Assigned(OnRestart) then OnRestart();
        end;

      { # Read }
      Hooks:= Default(THooks);
      Hooks.OnObject:= OnObject;
      Hooks.Filter  := Filter;
      Hooks.FastLine:= FastLine;
      readLines(Stream, Size, Hooks, Cursor);
      if StoppedEarly
      then Cursor.WriteStamp:= 0
      else Cursor.WriteStamp:= Stamp;
    FINALLY
      FreeAndNil(Stream);
    END;
  FINALLY
    FBusy:= FALSE;
  END;
end;


end.
