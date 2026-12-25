unit LightVcl.Graph.ResizeWinThumb;

{=============================================================================================================
   Gabriel Moraru
   2026.01
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
   Generates thumbnails for files using Windows Shell APIs.
   Uses IShellItemImageFactory (GenerateThumbnail) or IExtractImage (GenerateThumbnail2).

   Source:
      https://www.experts-exchange.com/questions/21330007/Thumbnail-in-TListView.html
      Prog.hu/tudastar/148932/fajlhoz-tartozo-windows-os-nezokep-lekerdezese#e3
--------------------------------------------------------------------------------------------------------------
   ISSUES:
      It seems it cannot generate images higher than 256px

   INPUT:
      Videos, Images.
      Note: If the input file is not supported it will return a bitmap with a system icon for that file type

   TESTER:
      c:\Projects\LightSaber ImageResampler Test\
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  Windows, SysUtils, ActiveX, ShellApi, CommCtrl, ShlObj,
  System.Classes, System.Math, Vcl.Graphics;

TYPE
  TFileThumb = class
  private
    FhImageList48: NativeUInt;    { HIMAGELIST is pointer-sized - Cardinal would truncate it on Win64 }
    FWidth: Integer;
    FIconSize: Integer;
    FBmp: TBitmap;
    FFilePath: String;
    procedure SetFile(const Value: String);
    procedure SetSize(Value: Integer);
  public
    property Width: Integer read FWidth write SetSize;
    property ThumbBmp: TBitmap read FBmp;
    property FilePath: String read FFilePath write SetFile;

    procedure GenerateThumbnail;
    procedure GenerateThumbnail2;

    constructor Create;
    destructor Destroy; override;
  end;

implementation

const
  MinSize = 52;
  { 8192, not 65535. SetSize clamps to this value and then calls FBmp.SetSize(MaxSize, MaxSize).
    At 65535 that is a 65535x65535 bitmap - 12.9 GB - which Windows refuses with "The handle is
    invalid.", so the clamp protected nothing: every size big enough to reach it still failed.
    8192x8192 at 32 bits is 256 MB, which Windows allocates, and it is wider than any thumbnail a
    real display needs. Chosen by Gabriel, 2026-09-04. }
  MaxSize = 8192;
  ColorFormat: DWORD = 24;
  IEIFLAG_OFFLINE = 8;
  IEIFLAG_SCREEN = $20;

constructor TFileThumb.Create;
var
  hImagList16, hImagList32: NativeUInt;   { SHGetFileInfo returns DWORD_PTR (the image-list handle when SHGFI_SYSICONINDEX is used) }
  ShInfo: TShFileInfo;
  IconHeight, IconWidth: Integer;
begin
  inherited;

  FWidth := 100;
  FFilePath := '';
  FBmp := TBitmap.Create;
  FBmp.PixelFormat := pf24Bit;

  // Retrieve system image list for icons
  hImagList32 := SHGetFileInfo(
    'file.txt', FILE_ATTRIBUTE_NORMAL, ShInfo, SizeOf(ShInfo),
    SHGFI_LARGEICON or SHGFI_SYSICONINDEX or SHGFI_USEFILEATTRIBUTES);

  hImagList16 := SHGetFileInfo(
    'file.txt', FILE_ATTRIBUTE_NORMAL, ShInfo, SizeOf(ShInfo),
    SHGFI_SMALLICON or SHGFI_SYSICONINDEX or SHGFI_USEFILEATTRIBUTES);

  { The arithmetic must run SIGNED. All three are NativeUInt, so when hImagList16 is smaller than
    hImagList32 the subtraction wraps below zero and a build with overflow checking on - which is
    what the Debug configuration uses - raises EIntOverflow. It did, in 21 tests of this unit on
    2026-09-03. Going through NativeInt gives exactly the same bit pattern the unsigned version
    produced with checking off, so a Release build is unchanged.
    Worth knowing: guessing the handle of the 48 pixel image list from the numeric values of two
    other handles is a trick, not an API. The line below only stops it raising. }
  FhImageList48 := NativeUInt(NativeInt(hImagList16) + (NativeInt(hImagList16) - NativeInt(hImagList32)));
  if ImageList_GetIconSize(FhImageList48, IconHeight, IconWidth) and (IconHeight = 48) then
    FIconSize := 48
  else
  begin
    FhImageList48 := hImagList32;
    if ImageList_GetIconSize(hImagList32, IconHeight, IconWidth) then
      FIconSize := IconHeight
    else
      FIconSize := 32;
  end;

  FBmp.SetSize(FWidth, FWidth);
  FBmp.Canvas.Brush.Color := GetSysColor(COLOR_WINDOW);
  FBmp.Canvas.FillRect(Rect(0, 0, FWidth, FWidth));
end;

destructor TFileThumb.Destroy;
begin
  FreeAndNil(FBmp);
  inherited;
end;

procedure TFileThumb.SetFile(const Value: String);
begin
  if Value = FFilePath then Exit;
  FFilePath := Value;
end;

procedure TFileThumb.SetSize(Value: Integer);
begin
  if Value = FWidth then Exit;
  FWidth := EnsureRange(Value, MinSize, MaxSize);
  FBmp.SetSize(FWidth, FWidth);
end;


{ Generates a thumbnail using IShellItemImageFactory (Windows Vista+).
  This is the preferred method as it supports larger thumbnail sizes.
  If the file does not exist or cannot be processed, returns a blank bitmap. }
procedure TFileThumb.GenerateThumbnail;
var
  ShellItem: IShellItem;
  ImageFactory: IShellItemImageFactory;
  hBmp: HBITMAP;
  Size1: TSize;
begin
  // Initialize the bitmap canvas
  FBmp.SetSize(FWidth, FWidth);
  FBmp.Canvas.Brush.Color := GetSysColor(COLOR_WINDOW);
  FBmp.Canvas.FillRect(Rect(0, 0, FWidth, FWidth));
  if (FFilePath = '') or not FileExists(FFilePath) then Exit;
  // Use IShellItemImageFactory for thumbnails
  if SHCreateItemFromParsingName(PChar(FFilePath), nil, IShellItem, ShellItem) <> S_OK then Exit;
  if ShellItem.QueryInterface(IShellItemImageFactory, ImageFactory) <> S_OK then Exit;
  // Request a thumbnail with the desired size
  Size1.cx := FWidth;
  Size1.cy := FWidth;
  if ImageFactory.GetImage(Size1, SIIGBF_RESIZETOFIT, hBmp) = S_OK
  then FBmp.Handle := hBmp; // Assign HBITMAP to TBitmap
end;



{ Generates a thumbnail using IExtractImage (legacy API).
  Limited to max 160 pixels. Prefer GenerateThumbnail for larger thumbnails.
  Falls back to drawing the file's system icon if thumbnail extraction fails.
  If the file does not exist or cannot be processed, returns a blank bitmap. }
procedure TFileThumb.GenerateThumbnail2;
var
  Path, Name: String;
  FolderISF, DesktopISF: IShellFolder;
  IExtractImg: IExtractImage;
  Attrib, Eaten: DWORD;
  PItemIDL: PItemIDList;
  MemAlloc: IMalloc;
  CharBuf: array[0..2047] of WideChar;
  hBmp: HBITMAP;
  Size1: TSize;
  Priority, Flags: Cardinal;
  GLResult: HRESULT;
  Mid: Integer;
  ShInfo: TShFileInfo;
begin
  // Reset bitmap size and clear content
  FBmp.SetSize(FWidth, FWidth);
  FBmp.Canvas.Brush.Color := GetSysColor(COLOR_WINDOW);
  FBmp.Canvas.FillRect(Rect(0, 0, FWidth, FWidth));

  if (FFilePath = '') or not FileExists(FFilePath) then Exit;

  Path := ExtractFilePath(FFilePath);
  Name := ExtractFileName(FFilePath);
  Mid := (FWidth - FIconSize) div 2;

  SHGetFileInfo(PChar(FFilePath), FILE_ATTRIBUTE_NORMAL, ShInfo, SizeOf(ShInfo), SHGFI_LARGEICON or SHGFI_SYSICONINDEX);
  ImageList_Draw(FhImageList48, ShInfo.iIcon, FBmp.Canvas.Handle, Mid, Mid, ILD_TRANSPARENT);

  if not ((Win32Platform = VER_PLATFORM_WIN32_NT) and (Win32MajorVersion >= 5)) then Exit;

  if (SHGetMalloc(MemAlloc) <> S_OK) or not Assigned(MemAlloc) or (SHGetDesktopFolder(DesktopISF) <> S_OK) then Exit;

  Attrib := 0;   { In/out parameter: which attributes to query. 0 = none }
  if DesktopISF.ParseDisplayName(0, nil, PWideChar(Path), Eaten, PItemIDL, Attrib) <> S_OK then Exit;

  GLResult := DesktopISF.BindToObject(PItemIDL, nil, IShellFolder, FolderISF);
  MemAlloc.Free(PItemIDL);
  if (GLResult <> S_OK) or not Assigned(FolderISF) then Exit;   { Folder vanished (unplugged drive/share)? Calling ParseDisplayName on a nil interface would AV }

  Attrib := 0;
  if FolderISF.ParseDisplayName(0, nil, PWideChar(Name), Eaten, PItemIDL, Attrib) <> S_OK then Exit;

  FolderISF.GetUIObjectOf(0, 1, PItemIDL, IExtractImage, nil, Pointer(IExtractImg));
  MemAlloc.Free(PItemIDL);

  if not Assigned(IExtractImg) then Exit;

  Size1.cx := FWidth;
  Size1.cy := FWidth;
  Flags := IEIFLAG_SCREEN or IEIFLAG_OFFLINE;
  Priority := 0;

  GLResult := IExtractImg.GetLocation(CharBuf, Length(CharBuf), Priority, Size1, ColorFormat, Flags);
  if (GLResult = S_OK) or (GLResult = E_PENDING) then
    if (IExtractImg.Extract(hBmp) = S_OK) and (hBmp <> 0)
    then FBmp.Handle := hBmp;
end;

end.
