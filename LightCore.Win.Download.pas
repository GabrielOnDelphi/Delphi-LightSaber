UNIT LightCore.Win.Download;

{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'LightCore.Win.Download is Windows-only. Its package LightCore.Win builds for Win32 and Win64 only.'}
{$ENDIF}

{-------------------------------------------------------------------------------------------------------------
   2026.12.03
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   DOWNLOADS A FILE FROM THE INTERNET
   Uses WinINet API

   Characteristics:
     - Maturity: A very old and stable Windows API.
     - Control: Offers low-level control if needed.
     - Windows Specific: Not portable.
     - Complexity: More verbose and requires manual management of many aspects (handles, buffers, headers).
     - Reliability: Can be very reliable but is also more susceptible to system-level IE/WinINet configurations or policies affecting its behavior.
       SSL/TLS capabilities depend on the OS version and its SChannel configuration.
--------------------------------------------------------------------------------------------------------------

   KNOWN ISSUES
     - Slow: WinHTTP is much faster than WinINet! More than 10x faster, at least for multiple connections.
       See: http://blog.synopse.info/post/2011/07/04/WinINet-vs-WinHTTP
     - CPU: Because of the REPEAT loop in DownloadBytes the CPU goes to 100%.
     - Freeze: The program does not exit until the download is complete!

   ALSO SEE:
       c:\Users\Public\Documents\Embarcadero\Studio\21.0\Samples\Object Pascal\RTL\HttpDownload\HttpDownloadDemo.dpr
       E:\Backups\My projects\2021\2021.03 Stormy\BSalsa EmbeddedWB\Demos\Various Demos\07 - IEDownload_Demo\IEDownload_Simple_Demo\

   Tester:
       c:\Projects\LightSaber\Demo\Core\Demo Internet\
       c:\Projects\Testers\Internet download tester images\

   https://stackoverflow.com/questions/6565567/which-is-the-common-average-buffer-size-for-internetreadfile

--------------------------------------------------------------------------------------------------------------

  Alternatives:
     LightCore.Download.pas (System.Net.HttpClient, every platform), LightVcl.Internet.Download.Indy.pas (Indy) - OK
     HTTPGet.pas
     UrlMon  -  UrlMon.UrlDownloadToFile (nil, <url>, <file destination path (PChar)>, 0, nil);  Don't know if it is thread-safe, UrlMon.pas is just an interface for calling UrlMon.dll, a Microsoft API. And yes, is a Borland unit \delphi6\source\rtl\Win\UrlMon.pas
     mORMot  - TSQLHttpClientWinSock.InternalRequest in mORMotHttpClient.pas. But that function is almost impossible to extract from that library

  Documentation:
     Post Request -  http://stackoverflow.com/questions/2977720/how-to-send-a-http-post-request-in-delphi-2010-using-wininet
     UNICODE      -  http://stackoverflow.com/questions/1847238/reading-web-pages-unicode
     MS API       -  http://msdn.microsoft.com/en-us/library/windows/desktop/aa385098%28v=vs.85%29.aspx
     TimeOut      -  http://www.experts-exchange.com/Programming/Languages/Pascal/Delphi/Internet/Q_24986068.html
     Cryer        -  http://www.cryer.co.uk/brian/delphi/wininet.htm#InternetOpenUrl

   Windows-only unit, package LightCore.Win. All three functions return a value and the whole transport is the Windows WinINet API: DownloadBytes and DownloadToFile return a Windows error code or the HTTP error status, and DownloadAsString returns an empty string on failure. A build for Android, macOS or iOS therefore stops at the top of this unit with a fatal compiler message. For a download that works on every platform use LightCore.Download, which is built on System.Net.HttpClient.
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
   Winapi.Windows, WinApi.WinInet,
   System.SysUtils; // System.Net.HttpClient;

CONST
   { User agent strings for HTTP requests.
     Currently DownloadBytes uses a hardcoded Firefox user agent.
     These constants are provided for future use or customization. }
   USER_AGENT_APP = 'DelphiApp/1.0 (Compatible; +http://GabrielMoraru.com)';
   USER_AGENT_MOZ = 'Mozilla/5.0 (compatible, MSIE 11, Windows NT 6.3; Trident/7.0; rv:11.0) like Gecko';



{ Silent. Does not raise exceptions on download error }
function DownloadAsString  (CONST URL: string; Referer: string= ''): string;

function DownloadBytes     (CONST Url, Referer: String; OUT Data: TBytes; PostData: String= ''; SSL: Boolean = FALSE): Cardinal;  overload;  { TESTED OK }
function DownloadToFile    (CONST URL, Referer, DestinationFile: string): Cardinal;                   overload;    { It can be used with text or binary files }


IMPLEMENTATION

USES
   LightCore.IO,
   LightCore.Internet;


//Hint: use TIdURI.URLEncode() in IdURI.pas to encode an URL.

{-----------------------------------------------------------------------------------------------------------------------
   Allows you to set referers, user agents, and other stuff.
   Source:
          http://stackoverflow.com/questions/1823542/how-to-send-a-http-post-request-in-delphi-using-wininet-api
          http://stackoverflow.com/questions/2977720/how-to-send-a-http-post-request-in-delphi-2010-using-wininet

   Returns zero on success.
   Returns the HTTP status (400..599) when the server answers with an HTTP error, for example 404 for a missing page. Data is then empty: the error page is not returned.
   Any other value is a Windows (WinINet) error code.

   Header:
      Accept:
         Tells server what we accept:
         To accept text use: "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"
         https://stackoverflow.com/questions/71188925/try-to-download-image-from-image-url-but-i-get-an-html-instead/71196534#71196534
         https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/Accept
-----------------------------------------------------------------------------------------------------------------------}

function DownloadBytes(CONST Url, Referer: String; OUT Data: TBytes; PostData: String= ''; SSL: Boolean = FALSE): Cardinal;   { TESTED OK }
VAR
  Buffer       : array[0..High(Word)*4] of Byte; { Buffer of 260KB }
  TempBytes    : TBytes;
  PostDataBytes: TBytes;   { UTF-8 encoded POST data for correct byte length }
  sMethod      : string;
  BytesRead    : Cardinal;
  pSession     : HINTERNET;
  pConnection  : HINTERNET;
  pRequest     : HINTERNET;
  Resource     : string;
  Root         : string;
  port         : Integer;
  flags        : DWord;
  Header       : string;
  StatusCode   : DWORD;
  StatusSize   : DWORD;
  HeaderIndex  : DWORD;
begin
  Result := WinApi.Windows.ERROR_SUCCESS;  // 0 indicates success
  SetLength(Data, 0);

  { Guard: UrlExtractDomainRelaxed raises on empty URL. Return an error code instead - this function must not raise. }
  if Trim(Url) = ''
  then EXIT(ERROR_INTERNET_UNRECOGNIZED_SCHEME);

  { An https:// URL requires the SECURE flag and port 443, even when the caller did not set the SSL parameter }
  if NOT SSL
  then SSL := SameText(System.Copy(Url, 1, 8), 'https://');

  pSession := InternetOpen(nil {USER_AGENT}, INTERNET_OPEN_TYPE_PRECONFIG, nil, nil, 0);
  if not Assigned(pSession) then
  begin
    Result := GetLastError();
    Exit;
  end;

  try
    { Autodetect port }
    port:= UrlExtractPort(URL);
    if port = 0 then
      if SSL
      then Port := INTERNET_DEFAULT_HTTPS_PORT
      else Port := INTERNET_DEFAULT_HTTP_PORT;

    { Root }
    Root:= UrlExtractDomainRelaxed(Url);
    if Root = '' then
    begin
      Result := ERROR_INTERNET_UNRECOGNIZED_SCHEME;
      Exit;
    end;

    pConnection := InternetConnect(pSession, PWideChar(Root), port, nil, nil, INTERNET_SERVICE_HTTP, 0, 0); { The second parameter of InternetConnect should contain only the name of the server, not the entire URL of the server-side script. }
    if not Assigned(pConnection) then
    begin
      Result := GetLastError();
      Exit;
    end;

    TRY
      if PostData = ''
      then sMethod := 'GET'
      else sMethod := 'POST';

      { INTERNET_FLAG_RELOAD: Forces download from origin server, not from cache }
      if SSL
      then flags := INTERNET_FLAG_SECURE OR INTERNET_FLAG_RELOAD OR INTERNET_FLAG_KEEP_CONNECTION
      else flags := INTERNET_FLAG_RELOAD OR INTERNET_FLAG_KEEP_CONNECTION;

      Resource := UrlExtractResourceParams(Url);  { I also need to keep the server parameters (stuff after '?') because in this case it specifies the image resolution: http://cams.sr-online.de/cgi-bin/getImage.php?w=1200 . Without 1200 I will retrieve file at 320x240 resolution }
      if Resource = ''
      then Resource := '/';

      pRequest:= HTTPOpenRequest(pConnection, PWideChar(sMethod), PWideChar(Resource), nil, nil, nil, flags, 0);  { The third parameter of HttpOpenRequest is the file name (URL) of the script }
      if not Assigned(pRequest) then
      begin
        Result := GetLastError();
        Exit;
      end;

      TRY
        Header := '';
        if Referer <> ''
        then Header := Header + 'Referer: ' + Referer + sLineBreak;
        Header := Header + 'User-Agent: Mozilla/5.0 (Windows NT 6.1; Win64; x64; rv:47.0) Gecko/20100101 Firefox/47.0' + sLineBreak;
        Header := Header + 'Accept: */*' + sLineBreak;
        Header := Header + 'Accept-Language: en-us,en;q=0.5' + sLineBreak;
        Header := Header + 'Accept-Charset: ISO-8859-1,utf-8;q=0.7,*;q=0.7' + sLineBreak;
        Header := Header + 'Keep-Alive: 70' + sLineBreak;
        Header := Header + 'Connection: keep-alive' + sLineBreak + sLineBreak;
        HttpAddRequestHeaders(pRequest, PWideChar(Header), Length(Header), HTTP_ADDREQ_FLAG_ADD);

        { Convert PostData to UTF-8 bytes for correct byte length calculation }
        if PostData <> ''
        then PostDataBytes := TEncoding.UTF8.GetBytes(PostData)
        else SetLength(PostDataBytes, 0);

        if not HTTPSendRequest(pRequest, nil, 0, Pointer(PostDataBytes), Length(PostDataBytes)) then
        begin
          Result := GetLastError();
          Exit;
        end;

        { An HTTP error (4xx, 5xx) still comes with a page (the 404 page). That page is not the requested file, so the status is returned and no data.
          HTTP_QUERY_FLAG_NUMBER returns the status as a DWORD: https://learn.microsoft.com/en-us/windows/win32/api/wininet/nf-wininet-httpqueryinfoa }
        StatusSize := SizeOf(StatusCode);
        HeaderIndex:= 0;
        if not HttpQueryInfo(pRequest, HTTP_QUERY_STATUS_CODE OR HTTP_QUERY_FLAG_NUMBER, @StatusCode, StatusSize, HeaderIndex) then
        begin
          Result := GetLastError();
          Exit;
        end;
        if StatusCode >= 400
        then EXIT(StatusCode);

        repeat
          ZeroMemory(@Buffer, SizeOf(Buffer));
          if not InternetReadFile(pRequest, @Buffer, SizeOf(Buffer), BytesRead) then
          begin
            Result := GetLastError();
            SetLength(Data, 0);
            Exit;
          end;

          if BytesRead = 0 then Break;

          SetLength(TempBytes, BytesRead);
          Move(Buffer[0], TempBytes[0], BytesRead);
          Data := Data + TempBytes;
        UNTIL BytesRead = 0;

      finally
        InternetCloseHandle(pRequest);
      end;
    finally
      InternetCloseHandle(pConnection);
    end;
  finally
    InternetCloseHandle(pSession);
  end;
end;


function DownloadToFile(CONST URL, Referer, DestinationFile: string): Cardinal;  { TESTED OK }
VAR BinData: TBytes;
begin
  if NOT ForceDirectoriesB(ExtractFilePath(DestinationFile))
  then raise Exception.Create('Cannot create directory: '+ ExtractFilePath(DestinationFile));

  Result:= DownloadBytes(URL, Referer, BinData);
  if Result = ERROR_SUCCESS
  then LightCore.IO.BytesToFile(DestinationFile, BinData, TRUE);
end;



{ Returns the downloaded file as string. Use it for HTML files.
  A byte-order mark selects its encoding, else UTF-8 is assumed. Bytes that are not valid in that encoding are decoded with the ANSI code page of Windows (TEncoding.Default).
  The validity check comes first because TEncoding.GetString raises EEncodingError on bytes that UTF-8 cannot map (c:\Delphi\Delphi 13\source\rtl\sys\System.SysUtils.pas, TEncoding.GetString, and TUTF8Encoding.Create, which sets MB_ERR_INVALID_CHARS). }
function DownloadAsString(CONST URL: string; Referer: string= ''): string;     { TESTED OK }
VAR
  BinData: TBytes;
  Encoding: TEncoding;
  PreambleSize, Count: Integer;
begin
  if DownloadBytes(URL, Referer, BinData) <> 0
  then EXIT('');

  Encoding:= NIL;   { NIL = detect: GetBufferEncoding returns the encoding of the BOM, or the default given here }
  PreambleSize:= TEncoding.GetBufferEncoding(BinData, Encoding, TEncoding.UTF8);
  Count:= Length(BinData) - PreambleSize;
  if (Count > 0) AND NOT Encoding.IsBufferValid(@BinData[PreambleSize], Count) then
    begin
      Encoding:= TEncoding.Default;
      PreambleSize:= 0;
      Count:= Length(BinData);
    end;

  Result:= Encoding.GetString(BinData, PreambleSize, Count);
end;





end.

