UNIT LightVcl.Graph.RainShelter;

{=============================================================================================================
   2026.12.22
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
  Reads/writes files in RainDrop format (own binary format).
  The file contains:
    * The original image as a JPG stream
    * A 2D array of bits (TPixelMap) - True bits correspond to pink pixels where water drops appear.

  LoadFromFile also reads the older formats, which have the signature 'Shelter' (see loadOldFormat and loadLisaShelter).
  SaveToFile always writes the current one.

  The animation is done by pluginRainDrop.pas

  See editor:
     LightVcl.Graph.Loader.RainEditorForm.pas
-----------------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  System.SysUtils, System.Classes,
  vcl.Graphics, Vcl.Imaging.Jpeg, LightCore.IO, LightCore.StreamBuff, LightCore.Graph.RainDropParams;

TYPE
   TPixelMap= array of array of Boolean;  { Map of bits. True bits correspond to a pink pixel (where we draw water) }

CONST
   RainDropFlt   = 'RainDrop animations|*.RainDrop';
   RainDropEditor= 'RainDropEditor.exe';

TYPE
  TRainShelter = class(TObject)
   private
     CONST ClassSignature = 'TRainShelter';
     procedure Clear;
     procedure loadPicture(Stream: TLightStream; w, h: Integer);
     function  loadOldFormat(Stream: TLightStream): Boolean;
     function  loadLisaShelter(Stream: TLightStream): Boolean;
     procedure useOldParams(CONST OldParams: array of Integer);
   public
     OrigImage : TBitmap;
     FileName  : string;
     PixelMap  : TPixelMap;
     Params    : RRaindropParams;
     destructor Destroy; override;

     function  ImportImage (aFileName: string): Boolean;
     function  LoadFromFile(aFileName: string): Boolean;
     procedure SaveToFile  (aFileName: string; Mask: TBitmap);
     procedure Save(Mask: TBitmap);

     class function LoadBitmap(const FileName: string): TBitmap; static;
  end;

function IsRainShelter       (CONST FileName: string): Boolean;


IMPLEMENTATION

USES
   System.Math, LightVcl.Graph.Convert, LightVcl.Graph.Loader;

CONST
  Verification= $50505050;   { File integrity marker written after the JPG stream }



{-------------------------------------------------------------------------------------------------------------
   UTILS
-------------------------------------------------------------------------------------------------------------}
function IsRainShelter(CONST FileName: string): Boolean;
VAR sExtension: string;
begin
 sExtension:= ExtractFileExt(FileName);
 Result:= SameText(sExtension, RainDrop);
end;




{-------------------------------------------------------------------------------------------------------------
   CTOR/DTOP
-------------------------------------------------------------------------------------------------------------}
destructor TRainShelter.Destroy;
begin
  Clear;
  inherited;
end;


procedure TRainShelter.Clear;
begin
  FileName:= '';
  FreeAndNil(OrigImage);
  SetLength(PixelMap, 0);   { Reset pixel map to prevent stale data }
end;


function TRainShelter.ImportImage(aFileName: string): Boolean;
begin
  Clear;
  FileName:= aFileName;
  OrigImage:= LightVcl.Graph.Loader.LoadGraph(aFileName, TRUE, TRUE);
  Result:= OrigImage <> NIL;
end;




{-------------------------------------------------------------------------------------------------------------
   SaveToFile
-------------------------------------------------------------------------------------------------------------}
CONST
  CurrVersion = 5;

procedure TRainShelter.Save(Mask: TBitmap);
begin
  if NOT IsRainShelter(FileName)
  then SaveToFile(ChangeFileExt(FileName, RainDrop), Mask)
  else SaveToFile(FileName, Mask);
end;


{ Note: Pink pixels (clFuchsia) in Mask indicate where water drops will appear }
procedure TRainShelter.SaveToFile(aFileName: string; Mask: TBitmap);
VAR
   x, y, w, h: Integer;
   b: Boolean;
   Stream: TLightStream;
begin
 Assert(Mask      <> NIL, 'TRainShelter.SaveToFile: Mask bitmap cannot be nil');
 Assert(OrigImage <> NIL, 'TRainShelter.SaveToFile: OrigImage cannot be nil');
 FileName:= aFileName;

 { The JPG is made before the file is opened: CreateWrite empties an existing file, and a picture that cannot be converted must not cost the user that file }
 Stream:= NIL;
 VAR JpgStream:= LightVcl.Graph.Convert.Bmp2JpgStream(OrigImage);
 TRY
   JpgStream.Position:= 0;

   { Prepare output stream }
   Stream:= TLightStream.CreateWrite(aFileName);
   Stream.WriteHeader(ClassSignature, CurrVersion);

   { Write img resolution }
   w:= OrigImage.Width;
   h:= OrigImage.Height;
   Stream.WriteCardinal(w);
   Stream.WriteCardinal(h);
   Params.Save(Stream);
   Stream.WritePaddingValidation;

   { Write size and JPG }
   VAR Count:= JpgStream.Size;
   Stream.WriteInteger(Count);         // Write the size of the original input image
   Stream.CopyFrom(JpgStream, Count);  // Write the whole JPG stream

   Stream.WriteCardinal(Verification);

   { Write pink pixels }
   for x := 0 to w-1 do
    for y := 0 to h-1 do
      begin
       b:= Mask.Canvas.Pixels[x, y]= clFuchsia;
       Stream.WriteBoolean(b);
      end;

 FINALLY
   FreeAndNil(Stream);
   FreeAndNil(JpgStream);
 END;
end;


{ The end of the file, the same in the current and in the older formats: size of the JPG, JPG, verification marker, pixel map.
  w, h = the image size written in the header }
procedure TRainShelter.loadPicture(Stream: TLightStream; w, h: Integer);
VAR
   Count: Integer;
   x, y: Integer;
   JpegImg: TJpegImage;
begin
 Count:= Stream.ReadInteger;
 if Count <= 0
 then RAISE Exception.Create('RainDrop file corrupted: invalid JPG stream size');  { TStream.CopyFrom(Count<=0) would rewind and copy the WHOLE file into JpgStream }

 { Load embedded JPG and convert to bitmap }
 OrigImage:= TBitmap.Create;
 VAR JpgStream:= TMemoryStream.Create;
 JpegImg:= TJpegImage.Create;
 TRY
   JpgStream.CopyFrom(Stream, Count);
   JpgStream.Position:= 0;
   JpegImg.LoadFromStream(JpgStream);
   OrigImage.Assign(JpegImg);   { Must be a bitmap for canvas operations }

   if (w <> OrigImage.Width) OR (h <> OrigImage.Height)
   then RAISE Exception.Create('RainDrop file corrupted: image dimensions mismatch');
 FINALLY
   FreeAndNil(JpegImg);
   FreeAndNil(JpgStream);
 END;

 { Verify file integrity }
 if Stream.ReadCardinal <> Verification
 then RAISE Exception.Create('RainDrop file corrupted: verification marker invalid');

 { Load pixel map (water drop positions) }
 SetLength(PixelMap, w, h);
 for x:= 0 to w-1 do
  for y:= 0 to h-1 do
    PixelMap[x, y]:= Stream.ReadBoolean;   { TRUE for any byte except 0: the old format wrote 255 }
end;


{ The five parameters of the older formats: Damping, TargetFPS, WaveAplitude, WaveTravelDist, DropInterval.
  The parameters that those formats do not have get their defaults. }
procedure TRainShelter.useOldParams(CONST OldParams: array of Integer);
begin
 Params.Reset;
 Params.Damping       := EnsureRange(OldParams[0], 1, 99);     { The same limits as in RRaindropParams.Load }
 Params.TargetFPS     := EnsureRange(OldParams[1], 1, 100);
 Params.WaveAplitude  := OldParams[2];
 Params.WaveTravelDist:= OldParams[3];
 Params.DropInterval  := OldParams[4];
end;


{ The old format: 'Shelter', version (Word), width, height (Cardinal), 1024 bytes, then as in loadPicture. Two variants:
    * the oldest files begin with 'Shelter' itself, and the 1024 bytes are all zero: no animation parameters, so the defaults count;
    * later files begin with the length of 'Shelter' (Cardinal), and the 1024 bytes begin with five parameters.
  Returns FALSE when the file is not in this format; the stream is then back at its start. }
function TRainShelter.loadOldFormat(Stream: TLightStream): Boolean;
CONST
   OldSignature = 'Shelter';
   OldVersion   = 1;
   OldPadding   = 1024;
VAR
   w, h: Integer;
   OldParams: array[0..4] of Integer;   { See useOldParams }
begin
 if Stream.Size < SizeOf(Cardinal)+ Length(OldSignature)+ SizeOf(Word) then EXIT(FALSE);

 if Stream.ReadInteger <> Length(OldSignature)
 then Stream.Position:= 0;
 Result:= (Stream.ReadCharsA(Length(OldSignature)) = OldSignature)
      AND (Stream.ReadWord = OldVersion);
 if NOT Result then
  begin
   Stream.Position:= 0;
   EXIT;
  end;

 w:= Stream.ReadCardinal;
 h:= Stream.ReadCardinal;

 Stream.ReadBuffer(OldParams, SizeOf(OldParams));
 Stream.ReadPadding0(OldPadding- SizeOf(OldParams));
 if OldParams[1] > 0                    { A frame rate of 0 = the file holds no parameters }
 then useOldParams(OldParams)
 else Params.Reset;

 loadPicture(Stream, w, h);
end;


{ The format between loadOldFormat and the current one: the header of TLightStream.WriteHeader ('LiSa', the length of 'Shelter' as Cardinal, 'Shelter',
  version as Word), width, height (Cardinal), five parameters, 64 bytes of validated padding, another 64 bytes of it, then as in loadPicture.
  The programs wrote version 1 first and version 3 later, with the same layout.
  The header is read here by hand, because TLightStream.ReadHeader writes an error into the log for each file that has another signature.
  Returns FALSE when the file is not in this format; the stream is then back at its start. }
function TRainShelter.loadLisaShelter(Stream: TLightStream): Boolean;
CONST
   Magic        = 'LiSa';
   OldSignature = 'Shelter';
   PaddingSize  = 64;
VAR
   w, h: Integer;
   Version: Word;
   OldParams: array[0..4] of Integer;   { See useOldParams }
begin
 if Stream.Size < Length(Magic)+ SizeOf(Cardinal)+ Length(OldSignature)+ SizeOf(Word) then EXIT(FALSE);

 Result:= (Stream.ReadCharsA(Length(Magic)) = Magic)
      AND (Stream.ReadInteger = Length(OldSignature))
      AND (Stream.ReadCharsA(Length(OldSignature)) = OldSignature);
 if Result then
  begin
   Version:= Stream.ReadWord;
   Result:= (Version = 1) OR (Version = 3);
  end;
 if NOT Result then
  begin
   Stream.Position:= 0;
   EXIT;
  end;

 w:= Stream.ReadCardinal;
 h:= Stream.ReadCardinal;

 Stream.ReadBuffer(OldParams, SizeOf(OldParams));
 Stream.ReadPaddingValidation(PaddingSize);
 Stream.ReadPaddingValidation(PaddingSize);
 useOldParams(OldParams);

 loadPicture(Stream, w, h);
end;


{-------------------------------------------------------------------------------------------------------------
   Reads the current and the older formats.
   Raises an exception if the file is corrupted (size mismatch or verification failure).
-------------------------------------------------------------------------------------------------------------}
function TRainShelter.LoadFromFile(aFileName: string): Boolean;
VAR
   w, h: Integer;
   Stream: TLightStream;
begin
 Result:= FALSE;
 Clear;
 FileName:= aFileName;

 Stream:= TLightStream.CreateRead(FileName);
 TRY
   if loadOldFormat(Stream)
   OR loadLisaShelter(Stream) then EXIT(TRUE);

   if Stream.ReadHeader(ClassSignature, CurrVersion) then
     begin
        { Read image dimensions }
        w:= Stream.ReadCardinal;
        h:= Stream.ReadCardinal;
        Params.Load(Stream);
        Stream.ReadPaddingValidation;
        loadPicture(Stream, w, h);
        Result:= TRUE;
     end;
 FINALLY
   FreeAndNil(Stream);
 END;
end;





{ Loads a RainDrop file and returns the original embedded image as a TBitmap }
class function TRainShelter.LoadBitmap(CONST FileName: string): TBitmap;
VAR
   Obj: TRainShelter;
begin
  Result:= NIL;
  Obj:= TRainShelter.Create;
  TRY
    if Obj.LoadFromFile(FileName)
    AND (Obj.OrigImage <> NIL) then
      begin
        Result:= TBitmap.Create;
        TRY
          Result.Assign(Obj.OrigImage);
        EXCEPT
          FreeAndNil(Result);   { Don't leak the half-built bitmap if Assign fails (OOM) }
          RAISE;
        END;
      end;
  FINALLY
    FreeAndNil(Obj);
  END;
end;



end.
