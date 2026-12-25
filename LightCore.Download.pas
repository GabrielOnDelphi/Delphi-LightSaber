UNIT LightCore.Download;

{-------------------------------------------------------------------------------------------------------------
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   DOWNLOADS A FILE FROM THE INTERNET
   Uses Delphi\source\rtl\net\System.Net.HttpClient.pas (Embarcadero)
--------------------------------------------------------------------------------------------------------------
   Intended for all new HTTP/S communication.
   Platform: Windows, macOS, Linux, iOS, and Android
   Features:
      TLS versions,
      redirects,
      cookies,
      easier to use than WinInet

   ALSO SEE:
       c:\Users\Public\Documents\Embarcadero\Studio\37.0\Samples\Object Pascal\RTL\HttpDownload\HttpDownloadDemo.dpr
       E:\Backups\My projects\2021\2021.03 Stormy\BSalsa EmbeddedWB\Demos\Various Demos\07 - IEDownload_Demo\IEDownload_Simple_Demo\

   Tester:
       c:\Projects\LightSaber\Demo\Core\Demo Internet\
       c:\Projects\Testers\Internet download tester images\

--------------------------------------------------------------------------------------------------------------
   If you get "ENetHTTPClientException 12175 - A security error occurred":
   12175 is ERROR_WINHTTP_SECURE_FAILURE (on Windows, THTTPClient uses WinHTTP) and usually points to SSL/TLS handshake problems.
   Solution:
     Make sure your OS has up-to-date root certificates.
     Set HttpClient.SecureProtocols to TLS 1.2 and TLS 1.3 (newer Delphi versions only). This unit already does it.
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  System.Classes, System.SysUtils, System.Net.HttpClient, System.IOUtils, System.Net.URLClient;


CONST
  HTTP_STATUS_OK = 200;

CONST
  USER_AGENT_STRING = 'DelphiApp/1.0 (MyApp HttpDownloader; +http://www.example.com)';
//USER_AGENT_STRING = 'Mozilla/5.0 (compatible, MSIE 11, Windows NT 6.3; Trident/7.0; rv:11.0) like Gecko';

TYPE
  RHttpOptions = Record
    UserAgent         : string;
    HandleRedirects   : Boolean;
    MaxRedirects      : Integer;
    AllowCookies      : Boolean;
    ResponseTimeout   : Integer; // Milliseconds
    ConnectionTimeout : Integer; // Milliseconds
    procedure Reset;             // Load default values in these fields
  end;

  PHttpOptions= ^RHttpOptions;


  { A download or a probe ended because TDownloadCancel.Cancel was called }
  EDownloadCancelled = class(Exception);

  { Ends downloads that run in other threads. Pass one object to one or more downloads (also at the same time), and call Cancel from any thread:
    each download then returns within a moment, whether it looks up the name, connects, waits for the answer or reads the body.
    Not covered: Windows looks for a proxy server before the connection, and that search ends by itself.
    It works once: after Cancel, every download that gets this object ends at once. For new downloads create a new object.
    The owner frees it only after the threads that use it have ended }
  TDownloadCancel = class
  strict private
    FCancelled: Boolean;
    FRunning  : Integer;                 { How many requests run now }
  public
    destructor Destroy; override;
    procedure Cancel;
    function  Execute(HttpClient: THTTPClient; CONST Request: IHTTPRequest; Body: TStream; CONST Headers: TNetHeaders): IHTTPResponse;   { Sends the request and waits for the end of the answer. Raises EDownloadCancelled after Cancel. Not for the main thread: it blocks }
    property  Cancelled: Boolean read FCancelled;
  end;


  { Why ProbeUrl got no answer. peNone = the server answered. peCancelled comes only when ProbeUrl got a TDownloadCancel }
  TUrlProbeError = (peNone, peNameNotFound, peNoConnection, peTimeout, peSecurity, peOther, peCancelled);

  { The answer of ProbeUrl }
  RUrlProbe = Record
    Status   : Integer;         // The HTTP status of the last request (200, 404). 0 = no answer, see Error
    FinalUrl : string;          // The address after all redirects
    MovedTo  : string;          // The address after the permanent redirects (301, 308) at the start of the chain. Empty = the address did not move for good
    Error    : TUrlProbeError;
    ErrorMsg : string;
  end;


{ Cancel: optional, see TDownloadCancel. A cancelled download fails with an ErrorMsg and saves no file }
procedure DownloadToFile  (CONST URL, SaveTo: string; OUT ErrorMsg: string; CustomHeaders: TNetHeaders = nil; HttpOptions: PHttpOptions = NIL; Cancel: TDownloadCancel = NIL);
function  DownloadToStream(CONST URL: string;         OUT ErrorMsg: string; CustomHeaders: TNetHeaders = nil; HttpOptions: PHttpOptions = NIL; Cancel: TDownloadCancel = NIL): TMemoryStream;

function  DownloadAsString(CONST URL: string;         OUT ErrorMsg: string; CustomHeaders: TNetHeaders = nil; HttpOptions: PHttpOptions = NIL; Cancel: TDownloadCancel = NIL): string; overload;
function  DownloadAsString(CONST URL: string): string; overload;


function ProbeUrl(CONST URL: string; HttpOptions: PHttpOptions = NIL; Cancel: TDownloadCancel = NIL): RUrlProbe;    { Asks the server whether URL exists, without downloading it. Follows the redirects. Does not raise }
function DownloadImageToFile(CONST URL, LocalPath: string; OUT DownloadedSize: Int64): Boolean;
function DownloadImageCancelable(CONST URL, LocalPath: string; OUT DownloadedSize: Int64; Cancel: TDownloadCancel): Boolean;    { DownloadImageToFile with a cancel. A name of its own, because programs assign DownloadImageToFile to a variable. After a cancel: FALSE, no file, no log line }
function IsHtmlPageFile(CONST FileName: string): Boolean;    { TRUE if the file starts like an HTML page (looks at the first 1 KB only). Raises if the file cannot be opened. }


IMPLEMENTATION

USES
  System.NetConsts, System.SyncObjs,
  LightCore, LightCore.IO, LightCore.TextFile, LightCore.AppData, LightCore.LogTypes, LightCore.Types;


CONST
  { Every request sends it, because the firewall of microchip.com answers 403 to a request without an Accept header, and THTTPClient sends none by itself.
    It means the same as no header: any media type (RFC 9110, sections 12.4.1 and 12.5.1). An Accept in CustomHeaders takes its place }
  ACCEPT_ANY = '*/*';

  sDownloadCancelled = 'Download cancelled';


procedure RHttpOptions.Reset;
begin
  UserAgent         := USER_AGENT_STRING;
  AllowCookies      := False; // Usually not needed for simple file/API downloads
  HandleRedirects   := TRUE;
  MaxRedirects      := 10;
  ConnectionTimeout := 60000; // 60 seconds
  ResponseTimeout   := 60000; // 60 seconds
end;


{--------------------------------------------------------------------------------------------------
   TDownloadCancel
--------------------------------------------------------------------------------------------------}
TYPE
  { Runs one request, so that the thread of the download stays free to cancel it.
    A thread of its own and not THTTPClient.BeginExecute: that one needs a second thread of the TTask pool while the download may block the first one,
    and 16 downloads in pool threads then got only 13 requests out in 20 s }
  TRequestThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Client  : THTTPClient;
    Request : IHTTPRequest;
    Body    : TStream;
    Headers : TNetHeaders;
    Response: IHTTPResponse;
    Error   : TObject;           { The exception of the request. NIL = none }
    destructor Destroy; override;
  end;


procedure TRequestThread.Execute;
begin
  try
    Response:= Client.Execute(Request, Body, Headers);
  except
    Error:= AcquireExceptionObject;      { TDownloadCancel.Execute raises it again in the thread of the download }
  end;
end;


destructor TRequestThread.Destroy;
begin
  inherited Destroy;
  FreeAndNil(Error);
end;


destructor TDownloadCancel.Destroy;
begin
  Assert(FRunning = 0, 'TDownloadCancel is freed while a download still uses it');
  inherited Destroy;
end;


procedure TDownloadCancel.Cancel;
begin
  FCancelled:= TRUE;                     { The loop in Execute sees it }
end;


{ On Windows Request.Cancel closes the WinHTTP handle of the request (TWinHTTPRequest.DoCancel in System.Net.HttpClient.Win.pas),
  and the WinHTTP call that waits on that handle then fails at once.
  It is called in every round, because THTTPClient.Execute clears a cancel that came just before it (DoResetCancel). A second Cancel of the same request does nothing.
  The loop ends: the request has its own time limits }
function TDownloadCancel.Execute(HttpClient: THTTPClient; CONST Request: IHTTPRequest; Body: TStream; CONST Headers: TNetHeaders): IHTTPResponse;
VAR
  Thread: TRequestThread;
  Error: TObject;
begin
  if FCancelled
  then raise EDownloadCancelled.Create(sDownloadCancelled);

  TInterlocked.Increment(FRunning);
  Thread:= TRequestThread.Create(TRUE);
  try
    Thread.Client := HttpClient;
    Thread.Request:= Request;
    Thread.Body   := Body;
    Thread.Headers:= Headers;
    Thread.Start;
    while NOT Thread.Finished do
      begin
        if FCancelled
        then Request.Cancel;
        Sleep(10);
      end;
    Thread.WaitFor;

    if FCancelled                        { Also when the answer came at the last moment: the caller wants it no more }
    then raise EDownloadCancelled.Create(sDownloadCancelled);

    if Thread.Error <> NIL then
      begin
        Error:= Thread.Error;
        Thread.Error:= NIL;              { The raise takes it over }
        raise Error;
      end;
    Result:= Thread.Response;
  finally
    FreeAndNil(Thread);
    TInterlocked.Decrement(FRunning);
  end;
end;


{ GET for the download routines }
function getUrl(HttpClient: THTTPClient; CONST URL: string; Body: TStream; CONST Headers: TNetHeaders; Cancel: TDownloadCancel): IHTTPResponse;
VAR Uri: TURI;               { Not a hidden one: see probeOnce }
begin
  if Cancel = NIL
  then EXIT(HttpClient.Get(URL, Body, Headers));

  Uri:= TURI.Create(URL);
  Result:= Cancel.Execute(HttpClient, HttpClient.GetRequest(sHTTPMethodGet, Uri), Body, Headers);
end;


{ Returns a new TMemoryStream instance if HTTP status is 200 OK. Caller must free the returned stream.
  Returns nil otherwise.
  ErrorMsg contains a textual error description ('HTTP error 404: Not Found', 'Download error: ...'); empty = success.
  Network/HTTP errors do not raise - they are reported via ErrorMsg.

You can pass Referers like this:
  var Headers: System.Net.URLClient.TNetHeaders;
  SetLength(Headers, 1);
  Headers[0].Name := 'Referer';
  Headers[0].Value:= 'http://GabrielMoraru.com';  }

function DownloadToStream(CONST URL: string; OUT ErrorMsg: string; CustomHeaders: TNetHeaders = nil; HttpOptions: PHttpOptions = nil; Cancel: TDownloadCancel = NIL): TMemoryStream;
VAR
  HttpClient: THTTPClient;
  Options: RHttpOptions;
  HttpResponse: IHTTPResponse;
begin
  Result:= NIL;
  ErrorMsg:= '';  { Empty means success }

  if HttpOptions = nil
  then Options.Reset
  else Options:= HttpOptions^;

  HttpClient:= THTTPClient.Create;
  try
    HttpClient.UserAgent         := Options.UserAgent;
    HttpClient.Accept            := ACCEPT_ANY;
    HttpClient.HandleRedirects   := Options.HandleRedirects;
    HttpClient.MaxRedirects      := Options.MaxRedirects;
    HttpClient.AllowCookies      := Options.AllowCookies;
    HttpClient.ResponseTimeout   := Options.ResponseTimeout;
    HttpClient.ConnectionTimeout := Options.ConnectionTimeout;
    HttpClient.SecureProtocols   := [THTTPSecureProtocol.TLS12, THTTPSecureProtocol.TLS13];

    Result:= TMemoryStream.Create;
    try
      HttpResponse:= getUrl(HttpClient, URL, Result, CustomHeaders, Cancel);
      if HttpResponse.StatusCode <> HTTP_STATUS_OK
      then
        begin
          ErrorMsg:= 'HTTP error ' + IntToStr(HttpResponse.StatusCode) + ': ' + HttpResponse.StatusText;
          FreeAndNil(Result);
        end;
    except
      on E: EDownloadCancelled do
        begin
          ErrorMsg:= E.Message;
          FreeAndNil(Result);
        end;
      on E: Exception do
        begin
          ErrorMsg:= 'Download error: ' + E.Message;
          FreeAndNil(Result);
        end;
    end;
  finally
    FreeAndNil(HttpClient);
  end;
end;


{ Does not raise exceptions; errors are indicated via ErrorMsg (empty = success). }
procedure DownloadToFile(CONST URL, SaveTo: string; OUT ErrorMsg: string; CustomHeaders: TNetHeaders = NIL; HttpOptions: PHttpOptions = NIL; Cancel: TDownloadCancel = NIL);
VAR
  Stream: TMemoryStream;
begin
  Stream:= DownloadToStream(URL, ErrorMsg, CustomHeaders, HttpOptions, Cancel);
  try
    if (ErrorMsg = '') AND (Stream <> NIL)
    then
      if Stream.Size > 0
      then
        try
          LightCore.IO.ForceDirectoriesB(TPath.GetDirectoryName(SaveTo));
          Stream.SaveToFile(SaveTo);
        except
          on E: Exception do
            ErrorMsg:= 'Download succeeded, but file save failed: ' + SaveTo + ' - ' + E.Message;
        end
      else
        ErrorMsg:= 'HTTP 200 OK, but content is empty!';
  finally
    FreeAndNil(Stream);
  end;
end;


{ Edge case: If server omits charset and content is UTF-8 without BOM, it may be misdecoded.
  This is rare with modern servers. }
function DownloadAsString(const URL: string; OUT ErrorMsg: string; CustomHeaders: TNetHeaders = nil; HttpOptions: PHttpOptions = nil; Cancel: TDownloadCancel = NIL): string;
var
  HttpClient: THTTPClient;
  Options: RHttpOptions;
  HttpResponse: IHTTPResponse;
begin
  Result:= '';
  ErrorMsg:= '';

  if HttpOptions = nil
  then Options.Reset
  else Options:= HttpOptions^;

  HttpClient:= THTTPClient.Create;
  try
    try
      HttpClient.UserAgent         := Options.UserAgent;
      HttpClient.Accept            := ACCEPT_ANY;
      HttpClient.HandleRedirects   := Options.HandleRedirects;
      HttpClient.MaxRedirects      := Options.MaxRedirects;
      HttpClient.AllowCookies      := Options.AllowCookies;
      HttpClient.ResponseTimeout   := Options.ResponseTimeout;
      HttpClient.ConnectionTimeout := Options.ConnectionTimeout;
      HttpClient.SecureProtocols   := [THTTPSecureProtocol.TLS12, THTTPSecureProtocol.TLS13];

      HttpResponse:= getUrl(HttpClient, URL, nil, CustomHeaders, Cancel);

      if HttpResponse.StatusCode = HTTP_STATUS_OK
      then Result:= HttpResponse.ContentAsString
      else ErrorMsg:= 'HTTP error ' + IntToStr(HttpResponse.StatusCode) + ': ' + HttpResponse.StatusText;
    except
      on E: EDownloadCancelled do
        ErrorMsg:= E.Message;
      on E: Exception do
        ErrorMsg:= 'Download error: ' + E.Message;
    end;
  finally
    FreeAndNil(HttpClient);
  end;
end;


{ Ignores errors: returns an empty string on failure. }
function DownloadAsString(CONST URL: string): string;
VAR
  ErrorMsg: string;
begin
  Result:= DownloadAsString(URL, ErrorMsg);
  { ErrorMsg is intentionally ignored - caller doesn't want error details }
end;


{ The kind of a failed request. THTTPClient of Windows puts the WinHTTP error code only into the message: 'Error sending data: (12007) ...' (SNetHttpClientSendError in System.NetConsts.pas).
  The codes: Winapi.WinHTTP.pas, WINHTTP_ERROR_BASE (12000) + n }
function probeErrorOf(E: Exception): TUrlProbeError;
begin
  if E is ENetHTTPCertificateException      then EXIT(peSecurity);
  if Pos('(12002)', E.Message) > 0          then EXIT(peTimeout);            { ERROR_WINHTTP_TIMEOUT }
  if Pos('(12007)', E.Message) > 0          then EXIT(peNameNotFound);       { ERROR_WINHTTP_NAME_NOT_RESOLVED }
  if Pos('(12029)', E.Message) > 0          then EXIT(peNoConnection);       { ERROR_WINHTTP_CANNOT_CONNECT }
  if Pos('(12175)', E.Message) > 0          then EXIT(peSecurity);           { ERROR_WINHTTP_SECURE_FAILURE }
  Result:= peOther;
end;


{ One request for ProbeUrl. HEAD first. A server that refuses HEAD, or answers it with an error, is asked again with GET, so a page counts as missing only when GET says so.
  The GET asks for one byte (Range), so a server that knows ranges sends no whole file }
function probeOnce(HttpClient: THTTPClient; CONST URL: string; Cancel: TDownloadCancel): IHTTPResponse;
VAR
  Uri: TURI;               { Not HttpClient.Head(URL): when that call raises (connection refused), its own hidden TURI loses a string }
  Headers: TNetHeaders;

  function send(CONST Method: string): IHTTPResponse;
  begin
    if Cancel = NIL
    then Result:= HttpClient.Execute(HttpClient.GetRequest(Method, Uri), NIL, Headers)
    else Result:= Cancel.Execute(HttpClient, HttpClient.GetRequest(Method, Uri), NIL, Headers);
  end;

begin
  Uri:= TURI.Create(URL);
  Headers:= NIL;
  Result:= send(sHTTPMethodHead);
  if Result.StatusCode < 400 then EXIT;

  SetLength(Headers, 1);
  Headers[0].Name := 'Range';
  Headers[0].Value:= 'bytes=0-0';
  Result:= send(sHTTPMethodGet);
end;


{ Asks the server whether URL exists, without downloading it.
  Does not raise: Status = 0 and Error say why there was no answer.
  Follows the redirects itself (at most HttpOptions.MaxRedirects), because MovedTo needs the code of each step:
    301 and 308 are permanent, so a link should name the new address (RFC 9110, sections 15.4.2 and 15.4.9);
    302, 303 and 307 are temporary or answer another question, so the link stays (sections 15.4.3, 15.4.4, 15.4.8) }
function ProbeUrl(CONST URL: string; HttpOptions: PHttpOptions = NIL; Cancel: TDownloadCancel = NIL): RUrlProbe;
VAR
  HttpClient: THTTPClient;
  Options: RHttpOptions;
  Response: IHTTPResponse;
  Location: string;
  Hops: Integer;
  Permanent: Boolean;
begin
  Result:= Default(RUrlProbe);
  Result.FinalUrl:= URL;

  if HttpOptions = NIL
  then Options.Reset
  else Options:= HttpOptions^;

  HttpClient:= THTTPClient.Create;
  try
    HttpClient.UserAgent         := Options.UserAgent;
    HttpClient.Accept            := ACCEPT_ANY;
    HttpClient.HandleRedirects   := FALSE;
    HttpClient.AllowCookies      := Options.AllowCookies;
    HttpClient.ResponseTimeout   := Options.ResponseTimeout;
    HttpClient.ConnectionTimeout := Options.ConnectionTimeout;
    HttpClient.SecureProtocols   := [THTTPSecureProtocol.TLS12, THTTPSecureProtocol.TLS13];

    Hops     := 0;
    Permanent:= TRUE;
    try
      repeat
        Response     := probeOnce(HttpClient, Result.FinalUrl, Cancel);
        Result.Status:= Response.StatusCode;
        if (Result.Status < 301) OR (Result.Status > 308) then Break;           { 304, 305 and 306 carry no new address: they end below, at the empty Location }

        Location:= Trim(Response.HeaderValue['Location']);
        if Location = '' then Break;

        Inc(Hops);
        if (Hops > Options.MaxRedirects) OR NOT Options.HandleRedirects then
          begin
            if Options.HandleRedirects
            then Result.ErrorMsg:= 'More than ' + IntToStr(Options.MaxRedirects) + ' redirects';
            Break;
          end;

        Result.FinalUrl:= TURI.PathRelativeToAbs(Location, TURI.Create(Result.FinalUrl));
        Permanent:= Permanent AND ((Result.Status = 301) OR (Result.Status = 308));
        if Permanent
        then Result.MovedTo:= Result.FinalUrl;
      until FALSE;
    except
      on E: EDownloadCancelled do
        begin
          Result.Status  := 0;
          Result.Error   := peCancelled;
          Result.ErrorMsg:= E.Message;
        end;
      on E: Exception do        { As DownloadToStream: every failure of the network goes to the caller in the result }
        begin
          Result.Status  := 0;
          Result.Error   := probeErrorOf(E);
          Result.ErrorMsg:= E.Message;
        end;
    end;
  finally
    FreeAndNil(HttpClient);
  end;
end;


CONST
  HTML_HEAD_SIZE = 1024;   { How many bytes IsHtmlPageFile reads from the start of the file }


{ TRUE if the file is an HTML page: after an optional UTF-8 BOM (EF BB BF) and white space, the first byte is '<',
  and the first HTML_HEAD_SIZE bytes hold '<html' or '<!doctype html' (any case).
  Size does not matter: some servers answer a dead image URL with their whole home page and HTTP 200.
  It compares bytes, so a binary file (JPEG, PNG) never goes through a text decoder. }
function IsHtmlPageFile(CONST FileName: string): Boolean;
VAR
  Stream: TFileStream;
  Head: TBytes;
  Count, i: Integer;
  HeadText: string;
begin
  Stream:= TFileStream.Create(FileName, fmOpenRead OR fmShareDenyWrite);
  try
    if Stream.Size < HTML_HEAD_SIZE
    then Count:= Stream.Size
    else Count:= HTML_HEAD_SIZE;
    SetLength(Head, Count);
    if Count > 0
    then Stream.ReadBuffer(Head[0], Count);
  finally
    FreeAndNil(Stream);
  end;

  { # Skip the BOM and the white space before the first tag }
  i:= 0;
  if (Count >= 3) AND (Head[0] = $EF) AND (Head[1] = $BB) AND (Head[2] = $BF)
  then i:= 3;
  while (i < Count) AND (Head[i] in [9, 10, 13, 32]) do
    Inc(i);
  if (i >= Count) OR (Head[i] <> Ord('<'))
  then EXIT(FALSE);

  { # Look for the tags. One Char per byte: the tags are plain ASCII }
  SetLength(HeadText, Count);
  for i:= 0 to Count-1 do
    HeadText[i+1]:= Char(Head[i]);
  HeadText:= LowerCase(HeadText);
  Result:= (Pos('<html', HeadText) > 0) OR (Pos('<!doctype html', HeadText) > 0);
end;


{ The older, looser test for a small file: the HTML tags may sit anywhere in the text }
function containsHtmlTags(CONST FileContent: string): Boolean;
begin
  Result:= (  (PosInsensitive('<html', FileContent) > 0)
          AND (PosInsensitive('<body', FileContent) > 0))
        OR (PosInsensitive('<!doctype ', FileContent) > 0)
        OR (PosInsensitive('<meta name', FileContent) > 0);
end;


{--------------------------------------------------------------------------------------------------
   Validates the downloaded file:
     - Rejects files smaller than 500 bytes
     - Detects HTML 404 pages disguised as downloadable files:
         any size:     the file starts like an HTML page (IsHtmlPageFile)
         under 25 KB:  the HTML tags appear anywhere in the file (containsHtmlTags)
   DownloadedSize is set to the file size on success, -1 on failure.
   A rejected file is deleted.
--------------------------------------------------------------------------------------------------}
function DownloadImageToFile(CONST URL, LocalPath: string; OUT DownloadedSize: Int64): Boolean;
begin
 Result:= DownloadImageCancelable(URL, LocalPath, DownloadedSize, NIL);
end;


function DownloadImageCancelable(CONST URL, LocalPath: string; OUT DownloadedSize: Int64; Cancel: TDownloadCancel): Boolean;
VAR
  ErrorMsg: string;
begin
 DownloadedSize:= -1;

 DownloadToFile(URL, LocalPath, ErrorMsg, NIL, NIL, Cancel);     { A 404 is rejected here. A "soft 404" (an HTML page sent with status 200) is not: the check below catches it }
 Result:= ErrorMsg = '';

 { Check if the program actually downloaded an image or just a '404 file not found' HTML file }
 if Result then
   begin
     DownloadedSize:= LightCore.IO.GetFileSize(LocalPath);

     if DownloadedSize < 500 then
       begin
         AppDataCore.LogInfo('File rejected because it is too small: '+ URL);
         Result:= FALSE;
       end
     else
       begin
         { Some websites return a downloadable 404 page that looks like HTML. The whole file is read only when it is small.
           laNever: a page instead of an image is a fault of the website, so the log window stays closed. }
         if IsHtmlPageFile(LocalPath)
         OR ((DownloadedSize < 25*KB) AND containsHtmlTags(StringFromFile(LocalPath))) then
           begin
             AppDataCore.LogWarn('Received HTML file from server instead of image file: '+ URL, laNever);
             Result:= FALSE;
           end;
       end;

     if NOT Result then
       begin
         DownloadedSize:= -1;             { Documented contract: DownloadedSize is -1 on failure }
         TryDeleteFile(LocalPath);        { Don't leave the rejected junk file on disk (callers treat failure as 'no file') }
       end;
   end
 else
   { laNever: a dead picture URL (404, no Internet) is not a fault of the program, so the log window stays closed. }
   if (Cancel = NIL) OR NOT Cancel.Cancelled
   then AppDataCore.LogWarn('Failed to download: '+ URL, laNever);
end;


end.
