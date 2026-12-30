UNIT LightCore.RecordFile;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   TRecordFile keeps one record in one file, together with the time when its values were read.
   For example the last known numbers of a window, so that the next start of the program can show them at once.

   The value is any record made of numbers, enumerations, sets, strings, records and dynamic arrays: its fields are found through the RTTI, so a new field needs no code here.
   A field without RTTI (an array or a set type written in the field itself) raises at the first use: give it a type with a name, or a dynamic array.

   This is a cache, not a document: a file written with other fields is ignored, never converted.
   For data that must survive a new version of the program use TLightStream (LightCore.StreamBuff.pas), field by field, with a version number.

   The file:
     Cardinal  Magic: a number that the program chooses. A file with another number is not ours.
     Cardinal  hash of the layout: the names and types of all fields.
               Another version of the program with other fields finds another hash and ignores the file: this is the version check.
               A string or a dynamic array has another size in a Win64 program, so a Win32 and a Win64 program do not read each other's files.
     Cardinal  hash of all bytes after it. A damaged or cut file is ignored.
     Double    when the values were read (local time)
     then the fields, one after the other. String and array = Integer count, then the characters or the items.

   Load never raises for what the disk holds: it answers FALSE, and Problem says why ('' = there is no file yet).
   Save writes only when the values differ from what the file holds, through a .tmp file and AtomicReplaceFileEx.
   Save never raises for a disk error either: Problem says why.
   Not thread-safe: use all objects of this class in one thread.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, System.Rtti, System.TypInfo;

TYPE
  TRecordFile = class
  private
    FFileName: string;
    FMagic   : Cardinal;
    FKey     : TBytes;       { The key of the values that the file holds; NIL = not known }
    FSavedAt : TDateTime;    { The time of the values that the file holds; 0 = not known }
    FProblem : string;
    FLocked  : Boolean;      { The file exists, but Load could not open it }
    function  readFile(Info: PTypeInfo; Value: Pointer; OUT ReadAt: TDateTime): Boolean;
    procedure writeFile(Info: PTypeInfo; Value: Pointer; ReadAt: TDateTime);
    function  pack(Info: PTypeInfo; Value: Pointer): TBytes;
  public
    class var WriteCount: Integer;       { Files written by this run of the program, and their bytes }
    class var BytesWritten: Int64;
    { Magic: any fixed number, the same for each version of the program }
    constructor Create(CONST FileName: string; Magic: Cardinal);
    { FALSE: there is no usable file. Value is then Default(T). }
    function  Load<T>(OUT Value: T; OUT ReadAt: TDateTime): Boolean;
    procedure Save<T>(CONST Value: T; ReadAt: TDateTime);  overload;
    { For values with parts that change by themselves ("2 h 10 min left"): Key is a copy of Value without them.
      Only a changed Key writes the file. }
    procedure Save<T>(CONST Value, Key: T; ReadAt: TDateTime);  overload;
    { For the close of the program: writes also when only ReadAt is newer than the one in the file }
    procedure SaveTime<T>(CONST Value: T; ReadAt: TDateTime);
    procedure SetKey<T>(CONST Key: T);   { After Load, when Save gets a Key too }
    { For a file that must not be overwritten unread. FALSE: it exists, but another program has kept it locked since Load.
      The first call that can open it puts its content into Value. }
    function  ReadLocked<T>(VAR Value: T): Boolean;
    property  Problem: string read FProblem;
  end;


IMPLEMENTATION

USES
  System.Hash, LightCore.IO;

CONST
  HEADER_BYTES = 3 * SizeOf(Cardinal);
  MAX_BYTES    = 64 * 1024 * 1024;    { A bigger file is not ours }

TYPE
  ERecordDamaged = class(Exception);

  { Walks a value through the RTTI, in one of three ways }
  TValueWalker = class
  private
    FContext: TRttiContext;
    FBytes  : TBytes;
    FPos    : Integer;
    procedure put(CONST Buf; Count: Integer);
    procedure get(VAR Buf; Count: Integer);
    function  getCount(MinItemBytes: Integer): Integer;
    function  fieldType(Field: TRttiField): TRttiType;
  public
    constructor Create(CONST Bytes: TBytes);
    procedure Write (Typ: TRttiType; P: PByte);
    procedure Read  (Typ: TRttiType; P: PByte);
    function  Layout(Typ: TRttiType): string;
    function  TypeOf(Info: PTypeInfo): TRttiType;
    function  AtEnd: Boolean;
    function  Written: TBytes;
  end;


constructor TValueWalker.Create(CONST Bytes: TBytes);
begin
  inherited Create;
  FContext:= TRttiContext.Create;
  FBytes  := Bytes;
end;


function TValueWalker.TypeOf(Info: PTypeInfo): TRttiType;
begin
  Result:= FContext.GetType(Info);
end;


function TValueWalker.fieldType(Field: TRttiField): TRttiType;
begin
  Result:= Field.FieldType;
  if Result = NIL
  then raise EInvalidOpException.Create('LightCore.RecordFile: the field ' + Field.Name + ' has a type without RTTI');
end;


procedure TValueWalker.put(CONST Buf; Count: Integer);
begin
  if Count = 0 then EXIT;
  if FPos + Count > Length(FBytes)
  then SetLength(FBytes, 2 * (FPos + Count));
  Move(Buf, FBytes[FPos], Count);
  Inc(FPos, Count);
end;


function TValueWalker.Written: TBytes;
begin
  Result:= Copy(FBytes, 0, FPos);
end;


procedure TValueWalker.get(VAR Buf; Count: Integer);
begin
  if Count = 0 then EXIT;
  if Count > Length(FBytes) - FPos
  then raise ERecordDamaged.Create('it ends too early');
  Move(FBytes[FPos], Buf, Count);
  Inc(FPos, Count);
end;


{ A count that needs more bytes than the file still has is damage: caught before the memory is reserved }
function TValueWalker.getCount(MinItemBytes: Integer): Integer;
begin
  get(Result, SizeOf(Result));
  if (Result < 0) OR (Int64(Result) * MinItemBytes > Length(FBytes) - FPos)
  then raise ERecordDamaged.Create('bad count ' + IntToStr(Result));
end;


function TValueWalker.AtEnd: Boolean;
begin
  Result:= FPos = Length(FBytes);
end;


procedure TValueWalker.Write(Typ: TRttiType; P: PByte);
VAR
  Field: TRttiField;
  Item: TRttiType;
  Count, i: Integer;
begin
  case Typ.TypeKind of
    tkInteger, tkInt64, tkEnumeration, tkFloat, tkSet, tkWChar: put(P^, Typ.TypeSize);
    tkUString:
      begin
        Count:= Length(PString(P)^);
        put(Count, SizeOf(Count));
        if Count > 0
        then put(PString(P)^[1], Count * SizeOf(Char));
      end;
    tkRecord, tkMRecord:
      for Field in Typ.GetFields do
        Write(fieldType(Field), P + Field.Offset);
    tkArray:
      begin
        Item:= TRttiArrayType(Typ).ElementType;
        for i:= 0 to TRttiArrayType(Typ).TotalElementCount - 1 do
          Write(Item, P + i * Item.TypeSize);
      end;
    tkDynArray:
      begin
        Item := TRttiDynamicArrayType(Typ).ElementType;
        Count:= DynArraySize(PPointer(P)^);
        put(Count, SizeOf(Count));
        for i:= 0 to Count - 1 do
          Write(Item, PByte(PPointer(P)^) + i * Item.TypeSize);
      end;
  else
    raise EInvalidOpException.Create('LightCore.RecordFile: the type ' + Typ.Name + ' cannot be kept');
  end;
end;


procedure TValueWalker.Read(Typ: TRttiType; P: PByte);
VAR
  Field: TRttiField;
  Item: TRttiType;
  Count, i: Integer;
  Len: NativeInt;
begin
  case Typ.TypeKind of
    tkInteger, tkInt64, tkEnumeration, tkFloat, tkSet, tkWChar: get(P^, Typ.TypeSize);
    tkUString:
      begin
        Count:= getCount(SizeOf(Char));
        SetLength(PString(P)^, Count);
        if Count > 0
        then get(PString(P)^[1], Count * SizeOf(Char));
      end;
    tkRecord, tkMRecord:
      for Field in Typ.GetFields do
        Read(fieldType(Field), P + Field.Offset);
    tkArray:
      begin
        Item:= TRttiArrayType(Typ).ElementType;
        for i:= 0 to TRttiArrayType(Typ).TotalElementCount - 1 do
          Read(Item, P + i * Item.TypeSize);
      end;
    tkDynArray:
      begin
        Item := TRttiDynamicArrayType(Typ).ElementType;
        Count:= getCount(1);
        Len  := Count;
        DynArraySetLength(PPointer(P)^, Typ.Handle, 1, @Len);
        for i:= 0 to Count - 1 do
          Read(Item, PByte(PPointer(P)^) + i * Item.TypeSize);
      end;
  else
    raise EInvalidOpException.Create('LightCore.RecordFile: the type ' + Typ.Name + ' cannot be kept');
  end;
end;


{ The names of the values of an enumeration count too: with one more value in the middle, an old number would mean another value }
function TValueWalker.Layout(Typ: TRttiType): string;
VAR
  Field: TRttiField;
  Ordinal: TRttiOrdinalType;
  i: Integer;
begin
  Result:= IntToStr(Ord(Typ.TypeKind)) + ':' + IntToStr(Typ.TypeSize);
  case Typ.TypeKind of
    tkRecord, tkMRecord:
      for Field in Typ.GetFields do
        Result:= Result + '(' + Field.Name + '=' + Layout(fieldType(Field)) + ')';
    tkArray: Result:= Result + '[' + Layout(TRttiArrayType(Typ).ElementType) + ']';
    tkDynArray: Result:= Result + '[' + Layout(TRttiDynamicArrayType(Typ).ElementType) + ']';
    tkEnumeration:
      begin
        Ordinal:= TRttiOrdinalType(Typ);
        if (Ordinal.MinValue = 0) AND (Ordinal.MaxValue < 256) then    { Not ByteBool and its like }
          for i:= 0 to Ordinal.MaxValue do
            Result:= Result + ',' + GetEnumName(Typ.Handle, i);
      end;
    tkInteger, tkInt64, tkFloat, tkSet, tkWChar, tkUString: ;
  else
    raise EInvalidOpException.Create('LightCore.RecordFile: the type ' + Typ.Name + ' cannot be kept');    { Also for an empty array, whose items Write never sees }
  end;
end;



{-------------------------------------------------------------------------------------------------------------
   TRecordFile
-------------------------------------------------------------------------------------------------------------}
constructor TRecordFile.Create(CONST FileName: string; Magic: Cardinal);
begin
  inherited Create;
  FFileName:= FileName;
  FMagic   := Magic;
end;


function TRecordFile.pack(Info: PTypeInfo; Value: Pointer): TBytes;
VAR Walker: TValueWalker;
begin
  Walker:= TValueWalker.Create(NIL);
  TRY
    Walker.Write(Walker.TypeOf(Info), Value);
    Result:= Walker.Written;
  FINALLY
    FreeAndNil(Walker);
  END;
end;


function layoutHash(Info: PTypeInfo): Cardinal;
VAR
  Walker: TValueWalker;
  Text: string;
begin
  Walker:= TValueWalker.Create(NIL);
  TRY
    Text:= Walker.Layout(Walker.TypeOf(Info));
  FINALLY
    FreeAndNil(Walker);
  END;
  Result:= Cardinal(THashFNV1a32.GetHashValue(Text));
end;


function TRecordFile.readFile(Info: PTypeInfo; Value: Pointer; OUT ReadAt: TDateTime): Boolean;
VAR
  Bytes: TBytes;
  Header: array[0..2] of Cardinal;
  Stream: TFileStream;
  Walker: TValueWalker;
begin
  Result  := FALSE;
  ReadAt  := 0;
  FProblem:= '';
  FKey    := NIL;
  FSavedAt:= 0;
  FLocked := FALSE;
  if NOT FileExists(FFileName) then EXIT;
  TRY
    { # The bytes }
    Stream:= TFileStream.Create(FFileName, fmOpenRead OR fmShareDenyWrite);
    TRY
      if (Stream.Size < HEADER_BYTES + SizeOf(TDateTime)) OR (Stream.Size > MAX_BYTES)
      then raise ERecordDamaged.Create('bad size ' + IntToStr(Stream.Size));
      Stream.ReadBuffer(Header, SizeOf(Header));
      SetLength(Bytes, Stream.Size - HEADER_BYTES);
      Stream.ReadBuffer(Bytes[0], Length(Bytes));
    FINALLY
      FreeAndNil(Stream);
    END;

    { # Are they ours? }
    if Header[0] <> FMagic
    then raise ERecordDamaged.Create('bad header');
    if Header[1] <> layoutHash(Info)
    then raise ERecordDamaged.Create('written by another version of the program');
    if Header[2] <> Cardinal(THashFNV1a32.GetHashValue(Bytes[0], Length(Bytes)))
    then raise ERecordDamaged.Create('damaged');

    { # The fields }
    Move(Bytes[0], ReadAt, SizeOf(ReadAt));
    Walker:= TValueWalker.Create(Copy(Bytes, SizeOf(ReadAt), Length(Bytes)));
    TRY
      Walker.Read(Walker.TypeOf(Info), Value);
      if NOT Walker.AtEnd
      then raise ERecordDamaged.Create('it is too long');
    FINALLY
      FreeAndNil(Walker);
    END;
    if ReadAt > Now
    then raise ERecordDamaged.Create('its time lies in the future');
    FKey    := pack(Info, Value);
    FSavedAt:= ReadAt;
    Result  := TRUE;
  EXCEPT
    on E: ERecordDamaged do FProblem:= FFileName + ' is ignored: ' + E.Message;
    on E: EFOpenError do
     begin
      FLocked := TRUE;
      FProblem:= FFileName + ' cannot be opened: ' + E.Message;
     end;
    on E: EStreamError    do FProblem:= FFileName + ' cannot be read: ' + E.Message;
  END;
end;


procedure TRecordFile.writeFile(Info: PTypeInfo; Value: Pointer; ReadAt: TDateTime);
VAR
  Bytes, Fields: TBytes;
  Header: array[0..2] of Cardinal;
  Stream: TFileStream;
  Tmp: string;
begin
  FProblem:= '';
  Fields:= pack(Info, Value);
  SetLength(Bytes, SizeOf(ReadAt) + Length(Fields));
  Move(ReadAt, Bytes[0], SizeOf(ReadAt));
  if Length(Fields) > 0
  then Move(Fields[0], Bytes[SizeOf(ReadAt)], Length(Fields));
  Header[0]:= FMagic;
  Header[1]:= layoutHash(Info);
  Header[2]:= Cardinal(THashFNV1a32.GetHashValue(Bytes[0], Length(Bytes)));

  Tmp:= FFileName + '.tmp';
  TRY
    Stream:= TFileStream.Create(Tmp, fmCreate);
    TRY
      Stream.WriteBuffer(Header, SizeOf(Header));
      Stream.WriteBuffer(Bytes[0], Length(Bytes));
    FINALLY
      FreeAndNil(Stream);
    END;
  EXCEPT
    on E: EStreamError do
     begin
      FProblem:= Tmp + ' cannot be written: ' + E.Message;
      EXIT;
     end;
  END;
  Inc(WriteCount);
  Inc(BytesWritten, HEADER_BYTES + Length(Bytes));
  TRY
    AtomicReplaceFileEx(Tmp, FFileName);
    FSavedAt:= ReadAt;
  EXCEPT
    on E: EOSError do FProblem:= FFileName + ' cannot be replaced: ' + SysErrorMessage(E.ErrorCode);
  END;
end;


function TRecordFile.Load<T>(OUT Value: T; OUT ReadAt: TDateTime): Boolean;
begin
  Value := Default(T);
  Result:= readFile(TypeInfo(T), @Value, ReadAt);
  if NOT Result
  then Value:= Default(T);      { What a damaged file filled before the damage was found }
end;


function TRecordFile.ReadLocked<T>(VAR Value: T): Boolean;
VAR
  New: T;
  ReadAt: TDateTime;
begin
  if FLocked AND Load<T>(New, ReadAt)
  then Value:= New;
  Result:= NOT FLocked;
end;


procedure TRecordFile.SetKey<T>(CONST Key: T);
begin
  FKey:= pack(TypeInfo(T), @Key);
end;


procedure TRecordFile.SaveTime<T>(CONST Value: T; ReadAt: TDateTime);
begin
  if ReadAt <= FSavedAt then EXIT;
  writeFile(TypeInfo(T), @Value, ReadAt);
  FKey:= NIL;                   { Value can differ from the one of the last Save, so the next Save must write }
end;


procedure TRecordFile.Save<T>(CONST Value: T; ReadAt: TDateTime);
begin
  Save<T>(Value, Value, ReadAt);
end;


procedure TRecordFile.Save<T>(CONST Value, Key: T; ReadAt: TDateTime);
VAR NewKey: TBytes;
begin
  NewKey:= pack(TypeInfo(T), @Key);
  if (Length(NewKey) = Length(FKey)) AND CompareMem(Pointer(NewKey), Pointer(FKey), Length(NewKey)) then EXIT;
  writeFile(TypeInfo(T), @Value, ReadAt);
  if FProblem = ''
  then FKey:= NewKey;           { After a failure the next Save tries again }
end;


end.
