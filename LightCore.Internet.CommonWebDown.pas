UNIT LightCore.Internet.CommonWebDown;

{-------------------------------------------------------------------------------------------------------------
   Gabriel Moraru
   2026.09.10
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt

  Common WebSite Downloader
  This tool will locate the high resolution images on webpages of popular websites like: Unsplash.com, Pexels, pixabay.com, wallpaperscraft.com (work in progress)
  Unsplash.com
    The user provides the URL of a web page that holds an image.
    The program will try to automatically locate the high res image from that page.
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  System.SysUtils, System.Net.URLClient, LightCore;

function GetUnsplashImage(CONST URL, LocalFile: string): Boolean;
function DownloadUnsplashPage(CONST URL: string; OUT ErrorMsg: string): string;
function ExtractUnsplashImageUrl(CONST HTMLBody: string): string;

IMPLEMENTATION

USES
  System.StrUtils,
  LightCore.AppData, LightCore.LogTypes, LightCore.Download, LightCore.HTML;


{--------------------------------------------------------------------------------------------------
   UNSPLASH
--------------------------------------------------------------------------------------------------}
{ Returns the image URL of the og:image meta tag of an Unsplash photo page, without its query string.
  A URL with no query string is returned whole.
  The tag is found by its property alone, so its other attributes (data-react-helmet) and their order do not matter.
  The marker ends with the closing quote, so og:image:alt and og:image:width do not match.
  Returns '' when the page has no such tag. }
function ExtractUnsplashImageUrl(CONST HTMLBody: string): string;
CONST
  Marker = 'property="og:image"';
VAR
  PropPos, TagStart, TagEnd: Integer;
  Tag: string;
begin
  PropPos := Pos(Marker, HTMLBody);
  if PropPos = 0 then EXIT('');

  { The '<' that opens the tag holding the marker }
  TagStart := PropPos;
  while (TagStart > 1) AND (HTMLBody[TagStart] <> '<') do
    Dec(TagStart);

  TagEnd := Pos('>', HTMLBody, PropPos);
  if TagEnd = 0
  then TagEnd := Length(HTMLBody);

  Tag := Copy(HTMLBody, TagStart, TagEnd - TagStart + 1);
  if NOT StartsText('<meta', Tag) then EXIT('');

  Result := ExtractAttribValue(Tag, 'content');
  Result := CopyTo(Result, 1, '?', FALSE, TRUE);
end;


{ Returns the HTML of an Unsplash photo page, or '' on failure (then ErrorMsg says why).
  Unsplash answers a request that has no Accept header with HTTP 401 and its "Anubis" bot-check page.
  THTTPClient on Windows sends no Accept header unless one is given. }
function DownloadUnsplashPage(CONST URL: string; OUT ErrorMsg: string): string;
VAR
  Headers: System.Net.URLClient.TNetHeaders;
begin
  SetLength(Headers, 1);
  Headers[0].Name  := 'Accept';
  Headers[0].Value := 'text/html,*/*';

  Result:= DownloadAsString(URL, ErrorMsg, Headers);
  { laNever: a page that cannot be downloaded is a fault of the website or of the connection, so the Log window stays closed. }
  if ErrorMsg <> ''
  then AppDataCore.LogWarn('DownloadUnsplashPage: ' + URL + ' -- ' + ErrorMsg, laNever);
end;


{ Downloads the high-resolution image from an Unsplash.com webpage.
  Parameters:
    URL       - The Unsplash webpage URL (e.g., https://unsplash.com/photos/0QkyEoTQ6Pc)
    LocalFile - The local path where the image will be saved
  Returns:
    TRUE if download succeeded, FALSE otherwise }
function GetUnsplashImage(CONST URL, LocalFile: string): Boolean;
VAR
  HighResImg, HTMLBody, ErrorMsg: string;
  Headers: System.Net.URLClient.TNetHeaders;
begin
  Assert(URL <> '', 'GetUnsplashImage: URL is empty');
  Assert(LocalFile <> '', 'GetUnsplashImage: LocalFile is empty');

  HTMLBody := DownloadUnsplashPage(URL, ErrorMsg);
  if HTMLBody = '' then EXIT(FALSE);

  HighResImg := ExtractUnsplashImageUrl(HTMLBody);
  { If the og:image tag is missing or the attribute parse returned empty, DownloadToFile with an empty URL
    produces a corrupt "successful" download — guard against that so the caller doesn't add a blank wallpaper. }
  if HighResImg = '' then EXIT(FALSE);

  { Set referer header to avoid 403 Forbidden }
  SetLength(Headers, 1);
  Headers[0].Name  := 'Referer';
  Headers[0].Value := URL;

  DownloadToFile(HighResImg, LocalFile, ErrorMsg, Headers);
  Result:= ErrorMsg = '';  { Empty ErrorMsg means success }
  { laNever: an image that cannot be downloaded is a fault of the website or of the connection, so the Log window stays closed. }
  if NOT Result
  then AppDataCore.LogWarn('GetUnsplashImage: download failed for ' + HighResImg + ' -- ' + ErrorMsg, laNever);
end;


end.
