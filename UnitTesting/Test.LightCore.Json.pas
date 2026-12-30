UNIT Test.LightCore.Json;

{=============================================================================================================
   Unit tests for LightCore.Json.pas: the safe accessors and TJsonlReader.

   The tests write their files into the folder 'Temp - LightCore.Json tests' beside the test EXE.
   The names are fixed and each run overwrites them: nothing is deleted.
=============================================================================================================}

INTERFACE

USES
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.JSON,
  LightCore.Json;

TYPE
  [TestFixture]
  TTestJsonAccessors = class
  private
    FRoot: TJSONObject;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure ParseJsonObject_OnlyOneCompleteObject;
    [Test]
    procedure NilObject_GivesDefault;
    [Test]
    procedure MissingKey_GivesDefault;
    [Test]
    procedure NullValue_GivesDefault;
    [Test]
    procedure Str_EachKind;
    [Test]
    procedure Bool_EachKind;
    [Test]
    procedure Int_EachKind;
    [Test]
    procedure Int_Limits;
    [Test]
    procedure Int64_EachKind;
    [Test]
    procedure Int64_AcceptText;
    [Test]
    procedure Float_EachKind;
    [Test]
    procedure Float_FailureClearsValue;
    [Test]
    procedure ObjArr_EachKind;
    [Test]
    procedure Calls_CanBeNested;
    [Test]
    procedure Key_IsCaseSensitive_FirstOneCounts;

    [Test]
    procedure JsonDepth_CountsLevels;

    [Test]
    procedure JsonDepth_BracketsInAString_DoNotCount;
  end;


  [TestFixture]
  TTestJsonlReader = class
  private
    FReader  : TJsonlReader;
    FCursor  : TJsonlCursor;
    FSeen    : string;       // the field "n" of each object the reader delivered, as '1,2,3,'
    FRestarts: Integer;
    FStopAt  : string;       // the callback stops the read at the object with this "n"
    function  OutFile(CONST FileName: string): string;
    function  WriteBytes(CONST FileName: string; CONST Bytes: TBytes): string;
    function  WriteText(CONST FileName, Text: string): string;
    procedure AppendText(CONST FilePath, Text: string);
    function  ReadAll(CONST FilePath: string; MaxLines: Integer= 0; TailBytes: Int64= 0): TJsonlRead;
    function  ReadNew(CONST FilePath: string): TJsonlRead;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    { ReadAll }
    [Test]
    procedure All_ReadsEachLine;
    [Test]
    procedure All_CrLf_Bom_And_NoLastLineFeed;
    [Test]
    procedure All_SkipsBrokenLines;
    [Test]
    procedure All_InvalidUtf8_CostsOneLine;
    [Test]
    procedure All_Utf8Text_IsKept;
    [Test]
    procedure All_DamagedBytes_NeverRaise;
    [Test]
    procedure All_EmptyFile;
    [Test]
    procedure All_MissingFile_Fails;
    [Test]
    procedure All_LockedFile_Fails;
    [Test]
    procedure All_LockedRegion_IsReported;
    [Test]
    procedure All_FileOpenForWriting_IsRead;
    [Test]
    procedure All_LineLongerThanBuffer;
    [Test]
    procedure All_LinesAcrossBlocks_AllArrive;
    [Test]
    procedure All_TooLongLine_IsSkipped;
    [Test]
    procedure All_Stop_EndsRead;
    [Test]
    procedure All_Cancel_EndsRead;
    [Test]
    procedure All_MaxLines_CountsEachLine;
    [Test]
    procedure All_Tail_StartsAtWholeLine;
    [Test]
    procedure All_CallbackException_ReachesCaller;
    [Test]
    procedure All_NestedUse_Raises;
    [Test]
    procedure MissingCallback_Raises;

    { ReadNew }
    [Test]
    procedure New_Unchanged_IsNotOpened;
    [Test]
    procedure New_ReadsOnlyAppendedLines;
    [Test]
    procedure New_HalfWrittenLine_IsReadWhenComplete;
    [Test]
    procedure New_CompleteLineWithoutLineFeed_IsReadOnce;
    [Test]
    procedure New_ShorterFile_RestartsFromStart;
    [Test]
    procedure New_AfterStop_GoesOn;
    [Test]
    procedure New_StopAtLastLine_ReadsNothingTwice;
    [Test]
    procedure New_AfterCancel_GoesOn;
    [Test]
    procedure New_FilterAndFastLine;
  end;


IMPLEMENTATION

USES
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  System.StrUtils;

CONST
  LF = #10;


{-------------------------------------------------------------------------------------------------------------
   TTestJsonAccessors
-------------------------------------------------------------------------------------------------------------}

procedure TTestJsonAccessors.Setup;
begin
  FRoot:= ParseJsonObject('{"s":"abc","empty":"","i":42,"neg":-7,"dec":5.0,"exp":1e3,"half":2.5,"big":3000000000,"huge":1e999,'
                        + '"digits":"17","dectext":"2.5","t":true,"f":false,"nul":null,"o":{"x":1},"a":[1,2]}');
  Assert.IsNotNull(FRoot);
end;


procedure TTestJsonAccessors.TearDown;
begin
  FreeAndNil(FRoot);
end;


procedure TTestJsonAccessors.ParseJsonObject_OnlyOneCompleteObject;
VAR
  Obj: TJSONObject;
  Bad: string;
begin
  Obj:= ParseJsonObject(' {"k":"v"} ');
  TRY
    Assert.IsNotNull(Obj);
    Assert.AreEqual('v', JsonStr(Obj, 'k'));
  FINALLY
    FreeAndNil(Obj);
  END;

  for Bad in TArray<string>.Create('', ' ', 'junk', '[1]', '5', 'null', '"text"', '{"k":', '{"k":1}{"k":2}', '{"k":1} x') do
    Assert.IsNull(ParseJsonObject(Bad), 'Text: '+ Bad);
end;


procedure TTestJsonAccessors.NilObject_GivesDefault;
begin
  Assert.AreEqual('d',        JsonStr  (NIL, 'k', 'd'));
  Assert.AreEqual(9,          JsonInt  (NIL, 'k', 9));
  Assert.AreEqual(Int64(9),   JsonInt64(NIL, 'k', 9));
  Assert.AreEqual(Double(9),  JsonFloat(NIL, 'k', 9), 0);
  Assert.IsTrue  (            JsonBool (NIL, 'k', TRUE));
  Assert.IsNull  (            JsonObj  (NIL, 'k'));
  Assert.IsNull  (            JsonArr  (NIL, 'k'));
end;


procedure TTestJsonAccessors.MissingKey_GivesDefault;
begin
  Assert.AreEqual('',         JsonStr  (FRoot, 'none'));
  Assert.AreEqual('d',        JsonStr  (FRoot, 'none', 'd'));
  Assert.AreEqual(0,          JsonInt  (FRoot, 'none'));
  Assert.AreEqual(9,          JsonInt  (FRoot, 'none', 9));
  Assert.AreEqual(Int64(9),   JsonInt64(FRoot, 'none', 9));
  Assert.AreEqual(Double(9),  JsonFloat(FRoot, 'none', 9), 0);
  Assert.IsFalse (            JsonBool (FRoot, 'none'));
  Assert.IsTrue  (            JsonBool (FRoot, 'none', TRUE));
  Assert.IsNull  (            JsonObj  (FRoot, 'none'));
  Assert.IsNull  (            JsonArr  (FRoot, 'none'));
end;


procedure TTestJsonAccessors.NullValue_GivesDefault;
begin
  Assert.AreEqual('',         JsonStr  (FRoot, 'nul'));       // not the text 'null'
  Assert.AreEqual('d',        JsonStr  (FRoot, 'nul', 'd'));
  Assert.AreEqual(9,          JsonInt  (FRoot, 'nul', 9));
  Assert.AreEqual(Int64(9),   JsonInt64(FRoot, 'nul', 9));
  Assert.AreEqual(Double(9),  JsonFloat(FRoot, 'nul', 9), 0);
  Assert.IsTrue  (            JsonBool (FRoot, 'nul', TRUE));
  Assert.IsNull  (            JsonObj  (FRoot, 'nul'));
  Assert.IsNull  (            JsonArr  (FRoot, 'nul'));
end;


procedure TTestJsonAccessors.Str_EachKind;
begin
  Assert.AreEqual('abc',   JsonStr(FRoot, 's',     'd'));
  Assert.AreEqual('',      JsonStr(FRoot, 'empty', 'd'));     // an empty string is a value
  Assert.AreEqual('42',    JsonStr(FRoot, 'i',     'd'));
  Assert.AreEqual('5.0',   JsonStr(FRoot, 'dec',   'd'));
  Assert.AreEqual('true',  JsonStr(FRoot, 't',     'd'));
  Assert.AreEqual('false', JsonStr(FRoot, 'f',     'd'));
  Assert.AreEqual('d',     JsonStr(FRoot, 'o',     'd'));
  Assert.AreEqual('d',     JsonStr(FRoot, 'a',     'd'));
end;


procedure TTestJsonAccessors.Bool_EachKind;
VAR Key: string;
begin
  Assert.IsTrue (JsonBool(FRoot, 't', FALSE));
  Assert.IsFalse(JsonBool(FRoot, 'f', TRUE));
  for Key in TArray<string>.Create('s', 'i', 'o', 'a') do
   begin
     Assert.IsTrue (JsonBool(FRoot, Key, TRUE),  Key);
     Assert.IsFalse(JsonBool(FRoot, Key, FALSE), Key);
   end;
end;


procedure TTestJsonAccessors.Int_EachKind;
VAR Key: string;
begin
  Assert.AreEqual(42, JsonInt(FRoot, 'i',   9));
  Assert.AreEqual(-7, JsonInt(FRoot, 'neg', 9));
  for Key in TArray<string>.Create('s', 'empty', 'digits', 'dec', 'exp', 'half', 'big', 'huge', 't', 'o', 'a') do
    Assert.AreEqual(9, JsonInt(FRoot, Key, 9), Key);
end;


procedure TTestJsonAccessors.Int_Limits;
VAR Obj: TJSONObject;
begin
  Obj:= ParseJsonObject('{"max":2147483647,"over":2147483648,"min":-2147483648,"under":-2147483649}');
  TRY
    Assert.AreEqual( 2147483647, JsonInt(Obj, 'max',   9));
    Assert.AreEqual(          9, JsonInt(Obj, 'over',  9));
    Assert.AreEqual(Low(Integer), JsonInt(Obj, 'min',  9));
    Assert.AreEqual(          9, JsonInt(Obj, 'under', 9));
  FINALLY
    FreeAndNil(Obj);
  END;
end;


procedure TTestJsonAccessors.Int64_EachKind;
VAR
  Key  : string;
  Value: Int64;
begin
  Assert.AreEqual(Int64(3000000000), JsonInt64(FRoot, 'big', 9));
  Assert.IsTrue(TryJsonInt64(FRoot, 'neg', Value));
  Assert.AreEqual(Int64(-7), Value);
  for Key in TArray<string>.Create('none', 'nul', 's', 'empty', 'digits', 'dec', 'exp', 'half', 'huge', 't', 'o', 'a') do
   begin
     Value:= 5;
     Assert.IsFalse(TryJsonInt64(FRoot, Key, Value), Key);
     Assert.AreEqual(Int64(0), Value, Key);
     Assert.AreEqual(Int64(9), JsonInt64(FRoot, Key, 9), Key);
   end;
end;


procedure TTestJsonAccessors.Int64_AcceptText;
VAR Value: Int64;
begin
  Assert.IsTrue(TryJsonInt64(FRoot, 'digits', Value, TRUE));
  Assert.AreEqual(Int64(17), Value);
  Assert.IsTrue(TryJsonInt64(FRoot, 'i', Value, TRUE));
  Assert.AreEqual(Int64(42), Value);
  Assert.IsFalse(TryJsonInt64(FRoot, 's',   Value, TRUE));
  Assert.IsFalse(TryJsonInt64(FRoot, 't',   Value, TRUE));
  Assert.IsFalse(TryJsonInt64(FRoot, 'nul', Value, TRUE));
end;


procedure TTestJsonAccessors.Float_EachKind;
VAR
  Key  : string;
  Value: Double;
begin
  Assert.AreEqual(Double(2.5),  JsonFloat(FRoot, 'half', 9), 0);
  Assert.AreEqual(Double(1000), JsonFloat(FRoot, 'exp',  9), 0);
  Assert.AreEqual(Double(42),   JsonFloat(FRoot, 'i',    9), 0);
  for Key in TArray<string>.Create('s', 'empty', 'dectext', 'huge', 't', 'o', 'a') do
    Assert.AreEqual(Double(9), JsonFloat(FRoot, Key, 9), 0, Key);
  Assert.IsTrue(TryJsonFloat(FRoot, 'dectext', Value, TRUE));
  Assert.AreEqual(Double(2.5), Value, 0);
end;


procedure TTestJsonAccessors.Float_FailureClearsValue;
VAR
  Key  : string;
  Value: Double;
begin
  for Key in TArray<string>.Create('none', 'nul', 's', 'huge') do
   begin
     Value:= 5;
     Assert.IsFalse(TryJsonFloat(FRoot, Key, Value), Key);
     Assert.AreEqual(Double(0), Value, 0, Key);
   end;
end;


procedure TTestJsonAccessors.ObjArr_EachKind;
VAR Key: string;
begin
  Assert.AreEqual(1, JsonInt(JsonObj(FRoot, 'o'), 'x'));
  Assert.AreEqual(2, JsonArr(FRoot, 'a').Count);
  for Key in TArray<string>.Create('s', 'i', 't', 'a') do
    Assert.IsNull(JsonObj(FRoot, Key), Key);
  for Key in TArray<string>.Create('s', 'i', 't', 'o') do
    Assert.IsNull(JsonArr(FRoot, Key), Key);
end;


procedure TTestJsonAccessors.Calls_CanBeNested;
begin
  Assert.AreEqual(1, JsonInt(JsonObj(FRoot, 'o'), 'x', 9));
  Assert.AreEqual(9, JsonInt(JsonObj(JsonObj(FRoot, 'none'), 'deeper'), 'x', 9));
end;


procedure TTestJsonAccessors.Key_IsCaseSensitive_FirstOneCounts;
VAR Obj: TJSONObject;
begin
  Obj:= ParseJsonObject('{"k":1,"K":2,"k":3}');
  TRY
    Assert.AreEqual(1, JsonInt(Obj, 'k'));
    Assert.AreEqual(2, JsonInt(Obj, 'K'));
  FINALLY
    FreeAndNil(Obj);
  END;
end;



{-------------------------------------------------------------------------------------------------------------
   TTestJsonlReader
-------------------------------------------------------------------------------------------------------------}

procedure TTestJsonlReader.Setup;
begin
  FReader  := TJsonlReader.Create;
  FCursor  := Default(TJsonlCursor);
  FSeen    := '';
  FStopAt  := '';
  FRestarts:= 0;
end;


procedure TTestJsonlReader.TearDown;
begin
  FreeAndNil(FReader);
  FSeen  := '';      // Test.LeakCount counts what a test leaves allocated
  FStopAt:= '';
end;


function TTestJsonlReader.OutFile(CONST FileName: string): string;
begin
  Result:= ExtractFilePath(ParamStr(0))+ 'Temp - LightCore.Json tests\';
  ForceDirectories(Result);
  Result:= Result+ FileName;
end;


function TTestJsonlReader.WriteBytes(CONST FileName: string; CONST Bytes: TBytes): string;
VAR Stream: TFileStream;
begin
  Result:= OutFile(FileName);
  Stream:= TFileStream.Create(Result, fmCreate);
  TRY
    if Length(Bytes) > 0
    then Stream.WriteBuffer(Bytes[0], Length(Bytes));
  FINALLY
    FreeAndNil(Stream);
  END;
end;


function TTestJsonlReader.WriteText(CONST FileName, Text: string): string;
begin
  Result:= WriteBytes(FileName, TEncoding.UTF8.GetBytes(Text));
end;


procedure TTestJsonlReader.AppendText(CONST FilePath, Text: string);
VAR
  Stream: TFileStream;
  Bytes : TBytes;
begin
  Bytes:= TEncoding.UTF8.GetBytes(Text);
  Stream:= TFileStream.Create(FilePath, fmOpenReadWrite or fmShareDenyNone);
  TRY
    Stream.Seek(Int64(0), soEnd);
    Stream.WriteBuffer(Bytes[0], Length(Bytes));
  FINALLY
    FreeAndNil(Stream);
  END;
end;


function TTestJsonlReader.ReadAll(CONST FilePath: string; MaxLines: Integer= 0; TailBytes: Int64= 0): TJsonlRead;
begin
  FSeen:= '';
  Result:= FReader.ReadAll(FilePath,
    procedure(Root: TJSONObject; VAR Stop: Boolean)
    begin
      FSeen:= FSeen+ JsonStr(Root, 'n', '?')+ ',';
      Stop:= (FStopAt <> '') AND (JsonStr(Root, 'n') = FStopAt);
    end, MaxLines, TailBytes);
end;


function TTestJsonlReader.ReadNew(CONST FilePath: string): TJsonlRead;
begin
  FSeen:= '';
  Result:= FReader.ReadNew(FilePath, FCursor,
    procedure(Root: TJSONObject; VAR Stop: Boolean)
    begin
      FSeen:= FSeen+ JsonStr(Root, 'n', '?')+ ',';
      Stop:= (FStopAt <> '') AND (JsonStr(Root, 'n') = FStopAt);
    end,
    procedure
    begin
      Inc(FRestarts);
    end);
end;


procedure TTestJsonlReader.All_ReadsEachLine;
begin
  Assert.AreEqual(jrFromStart, ReadAll(WriteText('plain.jsonl', '{"n":1}'+ LF+ '{"n":2}'+ LF+ '{"n":3}'+ LF)));
  Assert.AreEqual('1,2,3,', FSeen);
  Assert.AreEqual(0, FReader.BrokenLines);
  Assert.AreEqual(Int64(24), FReader.BytesRead);      // 3 lines of 7 bytes, 3 line feeds
  Assert.AreEqual('', FReader.LastError);
  Assert.IsFalse(FReader.StoppedEarly);
end;


procedure TTestJsonlReader.All_CrLf_Bom_And_NoLastLineFeed;
begin
  ReadAll(WriteText('crlf.jsonl', #$FEFF'{"n":1}'#13#10#13#10'{"n":2}'#13#10'{"n":3}'));
  Assert.AreEqual('1,2,3,', FSeen);
  Assert.AreEqual(0, FReader.BrokenLines);            // the empty line is not a broken one
end;


procedure TTestJsonlReader.All_SkipsBrokenLines;
begin
  ReadAll(WriteText('broken.jsonl', '{"n":1}'+ LF+ '{"n":'+ LF+ 'junk'+ LF+ '[5]'+ LF+ 'null'+ LF+ '{"n":2}{"n":3}'+ LF+ '{"n":4}'+ LF+ '{"n":5'));
  Assert.AreEqual('1,4,', FSeen);
  Assert.AreEqual(5, FReader.BrokenLines);            // the last line has no line feed: it may still be written, so it does not count
end;


procedure TTestJsonlReader.All_InvalidUtf8_CostsOneLine;
VAR
  Bytes: TBytes;
  i    : Integer;
begin
  Bytes:= TEncoding.UTF8.GetBytes('{"n":1}'+ LF+ '{"n":2,"t":"#"}'+ LF+ '{"n":3}'+ LF);
  for i:= 0 to High(Bytes) do
    if Bytes[i] = Ord('#')
    then Bytes[i]:= $FF;                              // $FF never occurs in UTF-8 (RFC 3629, section 1)
  Assert.AreEqual(jrFromStart, ReadAll(WriteBytes('invalid utf8.jsonl', Bytes)));
  Assert.AreEqual('1,3,', FSeen);
  Assert.AreEqual(1, FReader.BrokenLines);
end;


procedure TTestJsonlReader.All_Utf8Text_IsKept;
CONST TEXT = 'a'#$00E9#$20AC#$D83D#$DE00;             // 1, 2, 3 and 4 bytes in UTF-8
VAR Got: string;
begin
  FReader.ReadAll(WriteText('utf8.jsonl', '{"t":"'+ TEXT+ '"}'+ LF),
    procedure(Root: TJSONObject; VAR Stop: Boolean)
    begin
      Got:= JsonStr(Root, 't');
    end);
  Assert.AreEqual(TEXT, Got);
end;


{ Changes each byte of the middle line to several bad values, and cuts the line at each position.
  The two good lines around it must always arrive. }
procedure TTestJsonlReader.All_DamagedBytes_NeverRaise;
CONST
  BAD: array[0..9] of Byte = ($00, $0D, $22, $5C, $7B, $80, $C3, $E2, $F0, $FF);
VAR
  Line, All, First, Last, Damaged: TBytes;
  i, k: Integer;
begin
  First:= TEncoding.UTF8.GetBytes('{"n":1}'+ LF);
  Last := TEncoding.UTF8.GetBytes(LF+ '{"n":9}'+ LF);
  Line := TEncoding.UTF8.GetBytes('{"x":"\u00e9\n'#$00E9#$20AC#$D83D#$DE00'","y":[-1.5e3,{"z":null}],"w":true}');

  for i:= 0 to High(Line) do
   begin
     All:= All+ First+ Copy(Line, 0, i)+ Last;
     for k:= 0 to High(BAD) do
      begin
        Damaged:= Copy(Line, 0, Length(Line));
        Damaged[i]:= BAD[k];
        All:= All+ First+ Damaged+ Last;
      end;
   end;

  Assert.WillNotRaiseAny(procedure begin ReadAll(WriteBytes('damaged.jsonl', All)); end);
  Assert.AreEqual(11 * Integer(Length(Line)), (Integer(Length(FSeen))- Integer(Length(ReplaceStr(FSeen, '1,', '')))) div 2, 'the good lines before');
  Assert.AreEqual(11 * Integer(Length(Line)), (Integer(Length(FSeen))- Integer(Length(ReplaceStr(FSeen, '9,', '')))) div 2, 'the good lines after');
  Assert.IsTrue(FReader.BrokenLines > Length(Line), 'the damaged lines');
end;


procedure TTestJsonlReader.All_EmptyFile;
begin
  Assert.AreEqual(jrFromStart, ReadAll(WriteText('empty.jsonl', '')));
  Assert.AreEqual('', FSeen);
  Assert.AreEqual('', FReader.LastError);
end;


procedure TTestJsonlReader.All_MissingFile_Fails;
begin
  Assert.AreEqual(jrFailed, ReadAll(OutFile('no such file.jsonl')));
  Assert.IsTrue(Pos('no such file.jsonl', FReader.LastError) > 0, FReader.LastError);
  Assert.AreEqual(0, FReader.FilesOpened);

  { The next call clears the error }
  ReadAll(WriteText('plain.jsonl', '{"n":1}'+ LF));
  Assert.AreEqual('', FReader.LastError);
end;


procedure TTestJsonlReader.All_LockedFile_Fails;
VAR
  Path: string;
  Lock: TFileStream;
begin
  Path:= WriteText('locked.jsonl', '{"n":1}'+ LF);
  Lock:= TFileStream.Create(Path, fmOpenReadWrite or fmShareExclusive);
  TRY
    Assert.AreEqual(jrFailed, ReadAll(Path));
    Assert.AreEqual(jrFailed, ReadNew(Path));
    Assert.IsTrue(FReader.LastError <> '');
    Assert.AreEqual(0, FRestarts);
  FINALLY
    FreeAndNil(Lock);
  END;
  Assert.AreEqual(jrFromStart, ReadNew(Path));
  Assert.AreEqual('1,', FSeen);
end;


{ Another program can lock a part of a file it shares: the open works, the read fails }
procedure TTestJsonlReader.All_LockedRegion_IsReported;
{$IFDEF MSWINDOWS}
VAR
  Path: string;
  Lock: TFileStream;
begin
  Path:= WriteText('locked region.jsonl', '{"n":1}'+ LF);
  Lock:= TFileStream.Create(Path, fmOpenReadWrite or fmShareDenyNone);
  TRY
    Assert.IsTrue(LockFile(Lock.Handle, 0, 0, 8, 0));
    TRY
      Assert.AreEqual(jrFromStart, ReadNew(Path));
      Assert.AreEqual('', FSeen);
      Assert.IsTrue(FReader.LastError <> '');
    FINALLY
      UnlockFile(Lock.Handle, 0, 0, 8, 0);
    END;
  FINALLY
    FreeAndNil(Lock);
  END;
  ReadNew(Path);
  Assert.AreEqual('1,', FSeen, 'the next read must get the line');
end;
{$ELSE}
begin
  Assert.IsTrue(FReader <> NIL, 'Windows only');
end;
{$ENDIF}


procedure TTestJsonlReader.All_FileOpenForWriting_IsRead;
VAR
  Path  : string;
  Writer: TFileStream;
begin
  Path:= WriteText('open for writing.jsonl', '{"n":1}'+ LF);
  Writer:= TFileStream.Create(Path, fmOpenReadWrite or fmShareDenyNone);
  TRY
    Assert.AreEqual(jrFromStart, ReadAll(Path));
    Assert.AreEqual('1,', FSeen);
  FINALLY
    FreeAndNil(Writer);
  END;
end;


procedure TTestJsonlReader.All_LineLongerThanBuffer;
VAR Len: Integer;
begin
  Len:= 0;
  FReader.ReadAll(WriteText('long line.jsonl', '{"n":1}'+ LF+ '{"t":"'+ StringOfChar('x', 2500000)+ '"}'+ LF+ '{"n":3}'+ LF),
    procedure(Root: TJSONObject; VAR Stop: Boolean)
    begin
      Len:= Len+ Length(JsonStr(Root, 't'));
      FSeen:= FSeen+ JsonStr(Root, 'n', '?')+ ',';
    end);
  Assert.AreEqual('1,?,3,', FSeen);
  Assert.AreEqual(2500000, Len);
end;


{ 30000 lines, more than 2 MB: many lines cross the edge of a block }
procedure TTestJsonlReader.All_LinesAcrossBlocks_AllArrive;
VAR
  Lines: TStringBuilder;
  i, Count, Wrong: Integer;
begin
  Lines:= TStringBuilder.Create;
  TRY
    for i:= 1 to 30000 do
      Lines.Append('{"n":').Append(i).Append(',"t":"').Append(StringOfChar('y', i mod 151)).Append('"}'+ LF);
    Count:= 0;
    Wrong:= 0;
    FReader.ReadAll(WriteText('many lines.jsonl', Lines.ToString),
      procedure(Root: TJSONObject; VAR Stop: Boolean)
      begin
        Inc(Count);
        if (JsonInt(Root, 'n') <> Count) OR (Length(JsonStr(Root, 't')) <> Count mod 151)
        then Inc(Wrong);
      end);
  FINALLY
    FreeAndNil(Lines);
  END;
  Assert.AreEqual(30000, Count);
  Assert.AreEqual(0, Wrong);
  Assert.AreEqual(0, FReader.BrokenLines);
end;


procedure TTestJsonlReader.All_TooLongLine_IsSkipped;
begin
  FReader.MaxLineBytes:= 100;
  { The first long line fits in one block, the second one needs several }
  ReadAll(WriteText('too long.jsonl', '{"n":1}'+ LF+ '{"n":2,"t":"'+ StringOfChar('x', 200)+ '"}'+ LF+ '{"n":3}'+ LF
                                    + '{"n":4,"t":"'+ StringOfChar('x', 3500000)+ '"}'+ LF+ '{"n":5}'+ LF));
  Assert.AreEqual('1,3,5,', FSeen);
  Assert.AreEqual(2, FReader.BrokenLines);
end;


procedure TTestJsonlReader.All_Stop_EndsRead;
begin
  FStopAt:= '2';
  ReadAll(WriteText('stop.jsonl', '{"n":1}'+ LF+ '{"n":2}'+ LF+ '{"n":3}'+ LF));
  Assert.AreEqual('1,2,', FSeen);
  Assert.IsTrue(FReader.StoppedEarly);
end;


procedure TTestJsonlReader.All_Cancel_EndsRead;
begin
  FReader.OnCancel:= function: Boolean begin Result:= TRUE; end;
  Assert.AreEqual(jrFromStart, ReadAll(WriteText('cancel.jsonl', '{"n":1}'+ LF)));
  Assert.AreEqual('', FSeen);
  Assert.IsTrue(FReader.StoppedEarly);
end;


procedure TTestJsonlReader.All_MaxLines_CountsEachLine;
VAR Path: string;
begin
  Path:= WriteText('head.jsonl', '{"n":1}'+ LF+ LF+ 'junk'+ LF+ '{"n":2}'+ LF+ '{"n":3}'+ LF);
  ReadAll(Path, 4);
  Assert.AreEqual('1,2,', FSeen);
  Assert.IsTrue(FReader.StoppedEarly);
  ReadAll(Path, 100);
  Assert.AreEqual('1,2,3,', FSeen);
  Assert.IsFalse(FReader.StoppedEarly);
end;


procedure TTestJsonlReader.All_Tail_StartsAtWholeLine;
VAR Path: string;
begin
  Path:= WriteText('tail.jsonl', '{"n":1}'+ LF+ '{"n":2}'+ LF+ '{"n":3}'+ LF);     // each line takes 8 bytes
  ReadAll(Path, 0, 16);
  Assert.AreEqual('2,3,', FSeen, 'the tail begins exactly at a line');
  ReadAll(Path, 0, 15);
  Assert.AreEqual('3,', FSeen, 'the tail begins inside a line');
  ReadAll(Path, 0, 3);
  Assert.AreEqual('', FSeen, 'no line begins in the tail');
  ReadAll(Path, 0, 24);
  Assert.AreEqual('1,2,3,', FSeen, 'the whole file');
  ReadAll(Path, 0, 1000);
  Assert.AreEqual('1,2,3,', FSeen, 'more than the file');
  ReadAll(Path, 1, 16);
  Assert.AreEqual('2,', FSeen, 'the first line of the tail');
end;


procedure TTestJsonlReader.All_CallbackException_ReachesCaller;
VAR Path: string;
begin
  Path:= WriteText('raise.jsonl', '{"n":1}'+ LF);
  Assert.WillRaise(
    procedure
    begin
      FReader.ReadAll(Path, procedure(Root: TJSONObject; VAR Stop: Boolean) begin raise EConvertError.Create('test'); end);
    end, EConvertError, 'the exception of the callback');
  ReadAll(Path);
  Assert.AreEqual('1,', FSeen, 'the reader must work after that');
end;


procedure TTestJsonlReader.All_NestedUse_Raises;
VAR Path: string;
begin
  Path:= WriteText('nested.jsonl', '{"n":1}'+ LF);
  Assert.WillRaise(
    procedure
    begin
      FReader.ReadAll(Path, procedure(Root: TJSONObject; VAR Stop: Boolean) begin ReadAll(Path); end);
    end, EInvalidOpException, 'one reader, two reads at once');
end;


procedure TTestJsonlReader.MissingCallback_Raises;
VAR Path: string;
begin
  Path:= WriteText('no callback.jsonl', '{"n":1}'+ LF);
  Assert.WillRaise(procedure begin FReader.ReadAll(Path, NIL);          end, EArgumentNilException, 'ReadAll');
  Assert.WillRaise(procedure begin FReader.ReadNew(Path, FCursor, NIL); end, EArgumentNilException, 'ReadNew');
  ReadAll(Path);
  Assert.AreEqual('1,', FSeen, 'the reader must work after that');
end;


procedure TTestJsonlReader.New_Unchanged_IsNotOpened;
VAR Path: string;
begin
  Path:= WriteText('unchanged.jsonl', '{"n":1}'+ LF);
  Assert.AreEqual(jrFromStart, ReadNew(Path));
  Assert.AreEqual('1,', FSeen);
  Assert.AreEqual(1, FRestarts);
  Assert.AreEqual(jrUnchanged, ReadNew(Path));
  Assert.AreEqual('', FSeen);
  Assert.AreEqual(1, FRestarts);
  {$IFDEF MSWINDOWS}
  Assert.AreEqual(1, FReader.FilesOpened);
  {$ENDIF}
end;


procedure TTestJsonlReader.New_ReadsOnlyAppendedLines;
VAR Path: string;
begin
  Path:= WriteText('append.jsonl', '{"n":1}'+ LF);
  ReadNew(Path);
  AppendText(Path, '{"n":2}'+ LF+ '{"n":3}'+ LF);
  Assert.AreEqual(jrAppended, ReadNew(Path));
  Assert.AreEqual('2,3,', FSeen);
  Assert.AreEqual(1, FRestarts);
  Assert.AreEqual(Int64(24), FReader.BytesRead);
end;


procedure TTestJsonlReader.New_HalfWrittenLine_IsReadWhenComplete;
VAR Path: string;
begin
  Path:= WriteText('half.jsonl', '{"n":1}'+ LF+ '{"n":');
  ReadNew(Path);
  Assert.AreEqual('1,', FSeen);
  AppendText(Path, '2}'+ LF);
  Assert.AreEqual(jrAppended, ReadNew(Path));
  Assert.AreEqual('2,', FSeen);
  Assert.AreEqual(0, FReader.BrokenLines);
end;


procedure TTestJsonlReader.New_CompleteLineWithoutLineFeed_IsReadOnce;
VAR Path: string;
begin
  Path:= WriteText('no line feed.jsonl', '{"n":1}');
  ReadNew(Path);
  Assert.AreEqual('1,', FSeen);
  AppendText(Path, #13#10'{"n":2}'+ LF);
  Assert.AreEqual(jrAppended, ReadNew(Path));
  Assert.AreEqual('2,', FSeen);

  { The text goes on without a line end: the line that was handled is a different one now, so all is read again }
  Path:= WriteText('no line feed.jsonl', '{"n":1}');
  FCursor:= Default(TJsonlCursor);
  ReadNew(Path);
  AppendText(Path, '{"n":2}'+ LF+ '{"n":3}'+ LF);
  Assert.AreEqual(jrFromStart, ReadNew(Path));
  Assert.AreEqual('3,', FSeen);
end;


procedure TTestJsonlReader.New_ShorterFile_RestartsFromStart;
VAR Path: string;
begin
  Path:= WriteText('shorter.jsonl', '{"n":1}'+ LF+ '{"n":2}'+ LF);
  ReadNew(Path);
  WriteText('shorter.jsonl', '{"n":7}'+ LF);
  Assert.AreEqual(jrFromStart, ReadNew(Path));
  Assert.AreEqual('7,', FSeen);
  Assert.AreEqual(2, FRestarts);
end;


procedure TTestJsonlReader.New_AfterStop_GoesOn;
VAR Path: string;
begin
  Path:= WriteText('stop and go on.jsonl', '{"n":1}'+ LF+ '{"n":2}'+ LF+ '{"n":3}'+ LF);
  FStopAt:= '1';
  ReadNew(Path);
  Assert.AreEqual('1,', FSeen);
  FStopAt:= '';
  Assert.AreEqual(jrAppended, ReadNew(Path));
  Assert.AreEqual('2,3,', FSeen);
  Assert.AreEqual(jrUnchanged, ReadNew(Path));
end;


procedure TTestJsonlReader.New_StopAtLastLine_ReadsNothingTwice;
VAR
  Path, Ending: string;
begin
  for Ending in TArray<string>.Create(LF, '') do
   begin
     Path:= WriteText('stop at last.jsonl', '{"n":1}'+ LF+ '{"n":2}'+ Ending);
     FCursor:= Default(TJsonlCursor);
     FStopAt:= '2';
     ReadNew(Path);
     Assert.AreEqual('1,2,', FSeen);
     Assert.IsFalse(FReader.StoppedEarly);
     Assert.AreEqual(jrUnchanged, ReadNew(Path));
   end;
end;


procedure TTestJsonlReader.New_AfterCancel_GoesOn;
VAR
  Path  : string;
  Blocks: Integer;
begin
  { Two lines of 1.5 MB: the first block holds no complete line, the second one holds line 1 }
  Path:= WriteText('cancel and go on.jsonl', '{"n":1,"t":"'+ StringOfChar('x', 1500000)+ '"}'+ LF
                                           + '{"n":2,"t":"'+ StringOfChar('x', 1500000)+ '"}'+ LF);
  Blocks:= 0;
  FReader.OnCancel:= function: Boolean
    begin
      Inc(Blocks);
      Result:= Blocks = 3;
    end;
  Assert.AreEqual(jrFromStart, ReadNew(Path));
  Assert.AreEqual('1,', FSeen);
  Assert.IsTrue(FReader.StoppedEarly);

  Assert.AreEqual(jrAppended, ReadNew(Path));
  Assert.AreEqual('2,', FSeen);
  Assert.AreEqual(1, FRestarts);
  Assert.IsFalse(FReader.StoppedEarly);
end;


procedure TTestJsonlReader.New_FilterAndFastLine;
VAR
  Path, Fast, Slow: string;
begin
  Path:= WriteText('filter.jsonl', '{"n":1}'#13#10'{"n":2}'+ LF+ '{"n":3}'+ LF);
  Fast:= '';
  Slow:= '';
  FReader.ReadNew(Path, FCursor,
    procedure(Root: TJSONObject; VAR Stop: Boolean)
    begin
      Slow:= Slow+ JsonStr(Root, 'n')+ ',';
    end,
    NIL,
    function(CONST Buf: TBytes; Start, Len: Integer): Boolean
    begin
      Result:= TEncoding.UTF8.GetString(Buf, Start, Len) <> '{"n":2}';
    end,
    function(CONST Buf: TBytes; Start, Len: Integer): Boolean
    begin
      Result:= TEncoding.UTF8.GetString(Buf, Start, Len) = '{"n":1}';      // without the CR
      if Result then Fast:= Fast+ '1,';
    end);
  Assert.AreEqual('1,', Fast);
  Assert.AreEqual('3,', Slow);
  Assert.AreEqual(0, FReader.BrokenLines);
end;


{ JsonDepth }

procedure TTestJsonAccessors.JsonDepth_CountsLevels;
begin
  Assert.AreEqual(0, JsonDepth(''));
  Assert.AreEqual(0, JsonDepth('5'));
  Assert.AreEqual(1, JsonDepth('{}'));
  Assert.AreEqual(1, JsonDepth('[1]'), 'one array');
  Assert.AreEqual(3, JsonDepth('{"a":[{"b":1}],"c":{}}'));
  Assert.AreEqual(2, JsonDepth('[[],[],[]]'), 'beside each other is not deeper');
  Assert.AreEqual(100000, JsonDepth(StringOfChar('[', 100000)), 'a text that is no JSON');
end;


procedure TTestJsonAccessors.JsonDepth_BracketsInAString_DoNotCount;
begin
  Assert.AreEqual(1, JsonDepth('{"a[[":"{{["}'));
  Assert.AreEqual(1, JsonDepth('{"a":"say \"[[\" twice"}'), 'an escaped quote does not end the string');
  Assert.AreEqual(2, JsonDepth('{"a":"c:\\","b":[]}'), 'an escaped backslash does not escape the quote behind it');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestJsonAccessors);
  TDUnitX.RegisterTestFixture(TTestJsonlReader);

end.
