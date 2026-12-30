UNIT Test.LightCore.Win.ShellIcon;

{=============================================================================================================
   Unit tests for LightCore.Win.ShellIcon.pas
   With the real Windows: the icons of files that every Windows 11 has.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils,
  DUnitX.TestFramework,
  LightCore.Win.ShellIcon;

TYPE
  [TestFixture]
  TTestShellIcon = class
  private
    FComStarted: HRESULT;
    function windowsFile(CONST Name: string): string;
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;
    [Test]
    [TestCase('100 %', '16')]
    [TestCase('150 %', '24')]
    [TestCase('200 %', '32')]
    procedure Icon_HasTheWantedSize(Size: Integer);
    [Test] procedure Icon_HasVisibleAndFreePixels;
    [Test] procedure Icon_RowsComeFromTheTop;
    [Test] procedure TwoPrograms_TwoIcons;
    [Test] procedure MissingFile_NoIcon;
    [Test] procedure PictureFile_IconOrSmallPicture;
    [Test] procedure StoreApp_HasItsOwnIcon;
  end;


IMPLEMENTATION

USES
  Winapi.Windows, Winapi.ActiveX, System.Classes, System.IOUtils;


procedure TTestShellIcon.Setup;
begin
  FComStarted:= CoInitializeEx(NIL, COINIT_APARTMENTTHREADED);
end;


procedure TTestShellIcon.TearDown;
begin
  if Succeeded(FComStarted)
  then CoUninitialize;
end;


function TTestShellIcon.windowsFile(CONST Name: string): string;
begin
  Result:= GetEnvironmentVariable('WINDIR') + '\' + Name;
end;


procedure TTestShellIcon.Icon_HasTheWantedSize(Size: Integer);
VAR Pixels: TIconPixels;
begin
  Pixels:= ReadShellIcon(windowsFile('explorer.exe'), Size);
  Assert.AreEqual(Size, Pixels.Width);
  Assert.AreEqual(Size, Pixels.Height);
  Assert.AreEqual<Integer>(Size * Size * 4, Length(Pixels.Bits));
end;


{ An icon with no alpha would be a black square on the screen }
procedure TTestShellIcon.Icon_HasVisibleAndFreePixels;
VAR
  Bits: TBytes;
  i, Full, Free, TooBright, Coloured: Integer;
begin
  Bits:= ReadShellIcon(windowsFile('explorer.exe'), 32).Bits;
  Full:= 0;
  Free:= 0;
  TooBright:= 0;
  Coloured:= 0;
  for i:= 0 to Length(Bits) div 4 - 1 do
   begin
    if Bits[i*4+3] = 255 then Inc(Full);
    if Bits[i*4+3] = 0   then Inc(Free);
    if (Bits[i*4+3] = 255) AND ((Bits[i*4] > 100) OR (Bits[i*4+1] > 100) OR (Bits[i*4+2] > 100))
    then Inc(Coloured);
    if (Bits[i*4] > Bits[i*4+3]) OR (Bits[i*4+1] > Bits[i*4+3]) OR (Bits[i*4+2] > Bits[i*4+3])
    then Inc(TooBright);
   end;
  Assert.IsTrue(Full > 200, 'opaque pixels: ' + IntToStr(Full));
  Assert.IsTrue(Free > 20,  'transparent pixels: ' + IntToStr(Free));
  Assert.IsTrue(Coloured > 100, 'coloured pixels: ' + IntToStr(Coloured));
  Assert.AreEqual(0, TooBright, 'a colour above its alpha: not multiplied with it');
end;


{ A 24-bit BMP file of 32 x 32: the upper half red, the lower half blue }
procedure WriteTwoColours(CONST FileName: string);
VAR
  Bytes: TBytes;
  i, Start: Integer;
begin
  SetLength(Bytes, 54 + 32 * 32 * 3);
  FillChar(Bytes[0], Length(Bytes), 0);
  Bytes[0]:= Ord('B');
  Bytes[1]:= Ord('M');
  PInteger(@Bytes[2])^ := Length(Bytes);
  PInteger(@Bytes[10])^:= 54;
  PInteger(@Bytes[14])^:= 40;
  PInteger(@Bytes[18])^:= 32;
  PInteger(@Bytes[22])^:= 32;
  PWord   (@Bytes[26])^:= 1;
  PWord   (@Bytes[28])^:= 24;
  for i:= 0 to 32 * 32 - 1 do
   begin
    Start:= 54 + i * 3;
    if i < 32 * 16                     { A BMP file starts with its lowest row }
    then Bytes[Start]    := 255
    else Bytes[Start + 2]:= 255;
   end;
  TFile.WriteAllBytes(FileName, Bytes);
end;


procedure TTestShellIcon.Icon_RowsComeFromTheTop;
VAR
  Name: string;
  Pixels: TIconPixels;
  Low: Integer;
begin
  Name:= TPath.Combine(TPath.GetTempPath, 'LightShellIcon_' + TGUID.NewGuid.ToString + '.bmp');
  WriteTwoColours(Name);
  TRY
    Pixels:= ReadShellIcon(Name, 32, FALSE);
  FINALLY
    System.SysUtils.DeleteFile(Name);
  END;
  Assert.AreEqual(32, Pixels.Width);
  Assert.AreEqual(32, Pixels.Height);
  Low:= (28 * 32 + 16) * 4;
  Assert.IsTrue(Pixels.Bits[(4 * 32 + 16) * 4 + 2] > 200, 'red above');
  Assert.IsTrue(Pixels.Bits[(4 * 32 + 16) * 4]     < 50,  'no blue above');
  Assert.IsTrue(Pixels.Bits[Low]     > 200, 'blue below');
  Assert.IsTrue(Pixels.Bits[Low + 2] < 50,  'no red below');
  Assert.AreEqual<Integer>(255, Pixels.Bits[Low + 3], 'a picture without transparency is opaque');
end;


{ The same red and blue picture, with IconOnly: the icon of the program for .bmp files }
procedure TTestShellIcon.PictureFile_IconOrSmallPicture;
VAR
  Name: string;
  Icon, Picture: TIconPixels;
begin
  Name:= TPath.Combine(TPath.GetTempPath, 'LightShellIcon_' + TGUID.NewGuid.ToString + '.bmp');
  WriteTwoColours(Name);
  TRY
    Picture:= ReadShellIcon(Name, 32, FALSE);
    Icon   := ReadShellIcon(Name, 32);
  FINALLY
    System.SysUtils.DeleteFile(Name);
  END;
  Assert.AreEqual<Integer>(32 * 32 * 4, Length(Picture.Bits));
  Assert.AreEqual<Integer>(32 * 32 * 4, Length(Icon.Bits));
  Assert.IsFalse(CompareMem(@Picture.Bits[0], @Icon.Bits[0], 32 * 32 * 4));
end;


procedure TTestShellIcon.TwoPrograms_TwoIcons;
VAR One, Two: TIconPixels;
begin
  One:= ReadShellIcon(windowsFile('explorer.exe'), 32);
  Two:= ReadShellIcon(windowsFile('regedit.exe'),  32);
  Assert.AreEqual(32, Two.Width);
  Assert.IsFalse(CompareMem(@One.Bits[0], @Two.Bits[0], 32 * 32 * 4));
end;


procedure TTestShellIcon.MissingFile_NoIcon;
VAR Pixels: TIconPixels;
begin
  Pixels:= ReadShellIcon('C:\No such folder\No such file.exe', 16);
  Assert.IsTrue(Pixels.Bits = NIL);
  Assert.AreEqual(0, Pixels.Width);
end;


{ The Settings app is on every Windows 11. In a 32-bit program IconOnly gives a blank white page for such a target. }
procedure TTestShellIcon.StoreApp_HasItsOwnIcon;
VAR
  Bits: TBytes;
  i, White: Integer;
begin
  Bits:= ReadShellIcon('shell:AppsFolder\windows.immersivecontrolpanel_cw5n1h2txyewy!microsoft.windows.immersivecontrolpanel', 16, FALSE).Bits;
  Assert.AreEqual<Integer>(16 * 16 * 4, Length(Bits));
  White:= 0;
  for i:= 0 to Length(Bits) div 4 - 1 do
    if (Bits[i*4] >= 248) AND (Bits[i*4+1] >= 248) AND (Bits[i*4+2] >= 248)
    then Inc(White);
  Assert.IsTrue(White < 64, 'the blank page: white pixels ' + IntToStr(White));
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestShellIcon);

end.
