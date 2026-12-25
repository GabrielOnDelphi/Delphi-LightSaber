UNIT LightCore.Internet.HTMLImg;

{-------------------------------------------------------------------------------------------------------------
   Gabriel Moraru
   2026.12.19
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt

   Simple HTML Parsing. Specialized in extracting images from a webpage.

   Process 'relative path' for IMG tags
   Extract IMG tags
   Extract URLs from IMG/A HREF tags

   FOR STORMY & AID

   Also see: c:\Projects-3rd_Packages\Third party packages\_Out\_TEMPORARY EXCLUDED (Don't delete them yet!)\uHTMLBuilder.pas
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
   System.SysUtils, System.NetEncoding, System.IOUtils, System.StrUtils, System.Classes;


{ <IMG> TAGS }
function ExtractIMGTags        (CONST HTMLBody: string): TStringList;            { Extract <IMG> tags images from HTML body }      { Old name: ExtractImage_Img }

{ URLs }
function ExtractImagesFromIMG  (CONST HTMLBody: string): TStringList;            { Extract images from <IMG src> tags }            { Old name: ExtractImage_Img }
function ExtractImagesFromAHREF(CONST HtmlBody: string): TStringList;            { Extract images from '<a href>' tags }           { Old name: ExtractImage_Href }
function ExtractImages         (CONST HtmlBody: string): TStringList;            { Extract images from '<a href>' and <img>'. }    { Old name: ExtractImages }

{ RELATIVE PATH }
function MakeImgRelativePaths(CONST HtmlBody, RelativeTo: string): string; { Locates all IMG tags in a HTML document and converts their SRC (paths) from full path to relative path }
function MakeImgRelativePath (CONST HtmlLine, RelativeTo: string): string;
function MakeImgFullPath     (CONST HtmlLine, Base: string): string;
function ExpandRelativePaths (CONST HtmlBody, Base: string): string;



IMPLEMENTATION

USES
   LightCore.IO, LightCore.Internet, LightCore, LightCore.HTML;



{ Extracts all <IMG> tags from a HTML
  Works if the tag is split on two lines. }
function ExtractIMGTags(CONST HTMLBody: string): TStringList;
VAR
   LowBody: string;
   Offset, TextLen, iEnd, iStart1: Integer;
   CurTag: string;
begin
 Result:= TStringList.Create;

 { Extract images from '<img>' }
 TextLen:= Length(HtmlBody);
 LowBody:= LowerCase(HtmlBody);
 Offset:= 1;
 REPEAT
   iStart1:= PosEx('<img ', LowBody, Offset);

   if iStart1> 0 then
    begin
      iEnd:= PosEx('>', HtmlBody, iStart1+7);
      if (iEnd> 0)
      then
       begin
        CurTag:= CopyTo(HtmlBody, iStart1, iEnd);
        if CurTag > ''
        then Result.Add(CurTag);

        Offset:= iEnd+1;
       end
      else
       Offset:= iStart1+ 3;
    end
   else Offset:= textlen;
  UNTIL Offset>= TextLen;
end;




{ Extracts URL of images from <IMG scr="xxx"> tags }
function ExtractImagesFromIMG(CONST HTMLBody: string): TStringList;   { Used by: StormyWebSite Builder 2017.08 / AID 2017.10 }
VAR
   i: Integer;
   CurTag, ImgURL: string;
   Tags: TStringList;
begin
 Tags:= ExtractIMGTags(HTMLBody);
 TRY
   Result:= TStringList.Create;
   for i:= 0 to Tags.Count-1 DO
    begin
     CurTag:= Tags[i];
     ImgURL:= ExtractAttribValue(CurTag, 'src');
     ImgURL:= CleanServerCommands(ImgURL);
     if ImgURL <> ''                                                   { Tags without src (or with unquoted src) would pollute the list with empty entries }
     then Result.Add(ImgURL);
    end;
 FINALLY
   FreeAndNil(Tags);
 END;
end;




{ Extract URLs of images from all <a href> tags in a HTML file.
  Return a list URLs.
  Example:  <a href="www.tst.com/1.jpg"> returns 'www.tst.com/1.jpg' }
function ExtractImagesFromAHREF(CONST HtmlBody: string): TStringList;
VAR
   CurTag, ImgURL: string;
   AHRefTags: TStringList;
begin
 Result:= TStringList.Create;

 { Extract images from '<a href>' }
 AHRefTags:= ExtractAhrefTags(HtmlBody);
 TRY
  for CurTag in AHRefTags DO
   begin
    ImgURL:= ExtractAttribValue(CurTag, 'href');
    if LightCore.IO.IsImage(ImgURL)
    then Result.Add(ImgURL);   { This is an <a href> tag so it contains no info about the size of the image }
   end;
 FINALLY
  FreeAndNil(AHRefTags);
 END;
end;




{ Extract images from '<a href>' and <img src="">'.
  Returns the URL of the image(s).
  ParentPageURL is the URL of the page from where the link was extracted. }
function ExtractImages(CONST HtmlBody: string): TStringList;   { Use a separate procedure to add ParentPageURL to all urls when necessary }
VAR
   Temp: TStringList;
begin
 Result:= TStringList.Create;

 { Extract images from '<a href>' }
 Temp:= ExtractImagesFromAHREF(HtmlBody);
 TRY
   Result.AddStrings(Temp);
 FINALLY
   FreeAndNil(Temp);
 END;

 { Extract URLs to images from <img src="URL"> }
 Temp:= ExtractImagesFromIMG(HtmlBody);
 TRY
   Result.AddStrings(Temp);
 FINALLY
   FreeAndNil(Temp);
 END;
end;




{-------------------------------------------------------------------------------------------------------------
   RELATIVE PATHS
-------------------------------------------------------------------------------------------------------------}

TYPE
  { Gives the new SRC of an image, or '' to leave its tag exactly as it is }
  TSrcConverter = function(CONST Src, Folder: string): string;


{ TRUE for an address with a scheme ('http:', 'data:', 'cid:') and for '//host/...'. A 'file:' address and a drive letter ('C:') are paths of a PC }
function isWebAddress(CONST Src: string): Boolean;
VAR P: Integer;
begin
 if StartsStr('//', Src) then EXIT(TRUE);
 P:= PosEx(':', Src);
 Result:= (P > 2)
      AND NOT StartsText('file:', Src)
      AND (Pos('/', Copy(Src, 1, P)) = 0)                  { 'img/a:b.png' has no scheme }
      AND (Pos('\', Copy(Src, 1, P)) = 0);
end;


{ TRUE for 'C:\x.png', 'C:/x.png', '\\server\share\x.png', 'file:///C:/x.png' }
function isFullPath(CONST Src: string): Boolean;
begin
 Result:= StartsText('file:', Src)
       OR StartsStr('\\', Src)
       OR ((Length(Src) > 1) AND (Src[2] = ':'));
end;


{ UrlEncode, but an escape that Text already holds ('%20') stays as it is. A '%' that starts no escape ('50%off.png') becomes '%25' (RFC 3986, section 2.1) }
function encodeKeepEscapes(CONST Text: string): string;
CONST Hex = ['0'..'9', 'A'..'F', 'a'..'f'];
VAR P, Start: Integer;
begin
 Result:= '';
 Start := 1;
 P:= Pos('%', Text);
 while P > 0 DO
   if (P+ 2 <= Length(Text)) AND CharInSet(Text[P+1], Hex) AND CharInSet(Text[P+2], Hex)
   then
    begin
     Result:= Result+ UrlEncode(Copy(Text, Start, P- Start))+ Copy(Text, P, 3);
     Start := P+ 3;
     P     := Pos('%', Text, Start);
    end
   else P:= Pos('%', Text, P+ 1);
 Result:= Result+ UrlEncode(Copy(Text, Start, MaxInt));
end;


{ The Windows path in Src: no 'file:///', '\' for '/', the escapes ('%20') and the HTML entities ('&amp;') decoded.
  Decode makes a space of a '+' (System.NetEncoding.pas, TURLEncoding), which is wrong in a path, so the '+' goes in as an escape.
  A '%' that starts no valid UTF-8 escape belongs to the file name: such a path is used without decoding }
function srcToDosPath(CONST Src: string): string;
VAR Path: string;
begin
 Path:= HtmlUnescape(Src);
 if StartsText('file:///', Path)
 then Path:= Copy(Path, 9, MaxInt);
 Path:= Convert2DosPath(Path);
 TRY
   Result:= TNetEncoding.URL.Decode(StringReplace(Path, '+', '%2B', [rfReplaceAll]));
 EXCEPT
   on EConvertError  do Result:= Path;
   on EEncodingError do Result:= Path;
 END;
end;


function relativeSrc(CONST Src, Folder: string): string;
VAR Base, Path: string;
begin
 if StartsText('data:', Src) then EXIT('');

 if isWebAddress(Src)
 then EXIT(encodeKeepEscapes(Src));

 if NOT isFullPath(Src)
 then EXIT(encodeKeepEscapes(Convert2LinuxPath(Src)));

 Base:= ExtractFilePath(Folder);
 Path:= srcToDosPath(Src);
 if StartsText('file:', Path) then EXIT('');               { 'file://server/share/x.png': no path that ExpandFileName knows }
 Path:= ExpandFileName(Path);                              { Resolves the '..' parts }
 if (Base = '') OR NOT StartsText(Base, Path)
 then EXIT('');                                            { Outside the folder: no relative path to it works on a web server, so the caller must still see the full path }
 Result:= HtmlEscape(UrlEncode(Convert2LinuxPath(Copy(Path, Length(Base)+ 1, MaxInt))));
end;


function fullSrc(CONST Src, Folder: string): string;
begin
 if isWebAddress(Src) then EXIT('');
 Result:= 'file:///'+ HtmlEscape(UrlEncode(Convert2LinuxPath(System.IOUtils.TPath.Combine(Folder, srcToDosPath(Src)))));
end;


{ Gives every <img> tag of HtmlLine the SRC that Convert returns.
  A tag with no SRC, with an empty one, or with no closing '>' on this line stays as it is }
function convertImgTags(CONST HtmlLine, Folder: string; Convert: TSrcConverter): string;
VAR
   LowLine, Tag, Src: string;
   iStart, iEnd, Copied: Integer;
begin
 Result := '';
 Copied := 0;                                              { The last character of HtmlLine that is in Result }
 LowLine:= LowerCase(HtmlLine);                            { Same length as HtmlLine: LowerCase changes only A-Z }
 iStart := Pos('<img', LowLine);
 while iStart > 0 DO
  begin
   iEnd:= PosEx('>', HtmlLine, iStart+ 1);
   if iEnd < 1 then Break;

   Tag:= Copy(HtmlLine, iStart, iEnd- iStart+ 1);
   Src:= Trim(ExtractAttribValue(Tag, 'src'));             { Example: <IMG src="file:///c:/My%20web%20site%20(template)/resources/R_screenshot__8556B707__B73E9467.PNG"> }
   if Src <> ''
   then Src:= Convert(Src, Folder);
   if Src <> ''
   then Tag:= ReplaceAttribValue(Tag, 'src', Src);

   Result:= Result+ Copy(HtmlLine, Copied+ 1, iStart- Copied- 1)+ Tag;
   Copied:= iEnd;
   iStart:= PosEx('<img', LowLine, iEnd+ 1);
  end;
 Result:= Result+ Copy(HtmlLine, Copied+ 1, MaxInt);
end;


{ Locates all IMG tags in a HTML document and converts their SRC (paths) from relative path to full path }
function ExpandRelativePaths(CONST HtmlBody, Base: string): string;
VAR
   i: Integer;
   TSL: TStringList;
begin
 TSL:= TStringList.Create;
 TRY
   TSL.Text:= HtmlBody;
   if TSL.Count = 0 then EXIT('');

   for i:= 0 to TSL.Count-1
    DO TSL[i]:= MakeImgFullPath(TSL[i], Base);

   Result:= TSL.Text;
 FINALLY
   FreeAndNil (TSL);
 END;
end;


{ Locates all IMG tags in a HTML document and converts their SRC (paths) from full path to relative path. Details: MakeImgRelativePath }
function MakeImgRelativePaths(CONST HtmlBody, RelativeTo: string): string;
VAR
   i: Integer;
   TSL: TStringList;
begin
 TSL:= TStringList.Create;
 TRY
   TSL.Text:= HtmlBody;
   if TSL.Count = 0 then EXIT('');

   for i:= 0 to TSL.Count-1
    DO TSL[i]:= MakeImgRelativePath(TSL[i], RelativeTo);

   Result:= TSL.Text;
 FINALLY
   FreeAndNil (TSL);
 END;
end;


{ Converts the SRC of every <img> tag in a HTML line from full path to a path relative to the folder RelativeTo (with its last '\').
  A full path outside that folder stays exactly as it is.
  In a web address and in a path that is already relative, only the characters that an address cannot hold (a space) are written as escapes }
function MakeImgRelativePath(CONST HtmlLine, RelativeTo: string): string;
begin
 Result:= convertImgTags(HtmlLine, RelativeTo, relativeSrc);
end;


{ Converts the SRC of every <img> tag in a HTML line from a path relative to the folder Base to full path ('file:///...'). A web address stays as it is }
function MakeImgFullPath(CONST HtmlLine, Base: string): string;
begin
 Result:= convertImgTags(HtmlLine, Base, fullSrc);
end;


end.
