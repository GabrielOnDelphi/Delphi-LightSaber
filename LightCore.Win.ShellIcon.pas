UNIT LightCore.Win.ShellIcon;

{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'LightCore.Win.ShellIcon is Windows-only. Its package LightCore.Win builds for Win32 and Win64 only.'}
{$ENDIF}

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Reads the icon of a file as Explorer shows it, in any size, with its transparency.
   No VCL, so a thread can read many icons. PremultipliedToBitmap (LightVcl.Graph.Util.pas) makes a TBitmap of the pixels.

   See also:
     LightVcl.Common.Shell.pas           - ExtractIconFromFile, an icon handle without a choice of the size
     LightVcl.Graph.ResizeWinThumb.pas   - a small picture of the content of a picture file

   https://learn.microsoft.com/en-us/windows/win32/api/shobjidl_core/nf-shobjidl_core-ishellitemimagefactory-getimage
   Tester: c:\Projects\LightSaber\UnitTesting\Test.LightCore.Win.ShellIcon.pas
=============================================================================================================}

INTERFACE

USES
  System.SysUtils;

TYPE
  { Rows from the top, 4 bytes per pixel: blue, green, red, alpha. The colours are multiplied with alpha, as AlphaBlend needs them. }
  TIconPixels = record
    Width, Height: Integer;
    Bits: TBytes;               { NIL: Windows has no icon }
  end;

{ Source:   a program, a document, a folder, a .lnk, or a target such as shell:AppsFolder\...
  Size:     width and height in pixels.
  IconOnly: TRUE  = the icon, never a small picture of the content.
            FALSE = the small picture when the file has one, else the icon. The picture keeps its proportions, so it can be smaller than Size in one direction.
                    Use FALSE for shell:AppsFolder\...: a 32-bit program gets a blank page there with TRUE.
  The calling thread must have COM started (CoInitializeEx). }
function ReadShellIcon(CONST Source: string; Size: Integer; IconOnly: Boolean = TRUE): TIconPixels;


IMPLEMENTATION

USES
  Winapi.Windows, Winapi.ActiveX, Winapi.ShlObj;


function readPixels(Bitmap: HBITMAP): TIconPixels;
VAR
  Head: tagBITMAP;
  Info: TBitmapInfo;
  DC: HDC;
  i, Alpha: Integer;
  Straight: Boolean;
begin
  Result:= Default(TIconPixels);
  if GetObject(Bitmap, SizeOf(Head), @Head) = 0 then EXIT;
  FillChar(Info, SizeOf(Info), 0);
  Info.bmiHeader.biSize       := SizeOf(Info.bmiHeader);
  Info.bmiHeader.biWidth      := Head.bmWidth;
  Info.bmiHeader.biHeight     := -Head.bmHeight;       { Negative: the rows come from the top }
  Info.bmiHeader.biPlanes     := 1;
  Info.bmiHeader.biBitCount   := 32;
  Info.bmiHeader.biCompression:= BI_RGB;
  SetLength(Result.Bits, Head.bmWidth * Head.bmHeight * 4);
  DC:= GetDC(0);
  TRY
    if GetDIBits(DC, Bitmap, 0, Head.bmHeight, @Result.Bits[0], Info, DIB_RGB_COLORS) = Head.bmHeight
    then
     begin
      Result.Width := Head.bmWidth;
      Result.Height:= Head.bmHeight;
     end
    else Result.Bits:= NIL;
  FINALLY
    ReleaseDC(0, DC);
  END;

  { AlphaBlend wants colours already multiplied with their alpha. The Shell gives the icons of programs without that, and some pictures with it.
    A colour above its alpha exists only when nothing was multiplied. }
  Straight:= FALSE;
  for i:= 0 to Length(Result.Bits) div 4 - 1 do
   begin
    Alpha:= Result.Bits[i*4+3];
    if (Result.Bits[i*4] > Alpha) OR (Result.Bits[i*4+1] > Alpha) OR (Result.Bits[i*4+2] > Alpha)
    then Straight:= TRUE;
   end;
  if Straight then
    for i:= 0 to Length(Result.Bits) - 1 do
      if i mod 4 <> 3
      then Result.Bits[i]:= Result.Bits[i] * Result.Bits[i OR 3] div 255;
end;


function ReadShellIcon(CONST Source: string; Size: Integer; IconOnly: Boolean = TRUE): TIconPixels;
VAR
  Factory: IShellItemImageFactory;
  Wanted: TSize;
  Bitmap: HBITMAP;
  Flags: Integer;
begin
  Result:= Default(TIconPixels);
  if Failed(SHCreateItemFromParsingName(PChar(Source), NIL, IShellItemImageFactory, Factory)) then EXIT;
  Wanted.cx:= Size;
  Wanted.cy:= Size;
  Flags:= SIIGBF_RESIZETOFIT;
  if IconOnly
  then Flags:= SIIGBF_ICONONLY;
  if Failed(Factory.GetImage(Wanted, Flags, Bitmap)) then EXIT;
  TRY
    Result:= readPixels(Bitmap);
  FINALLY
    DeleteObject(Bitmap);
  END;
end;


end.
