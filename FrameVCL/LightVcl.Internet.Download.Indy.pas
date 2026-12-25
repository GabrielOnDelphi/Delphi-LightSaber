UNIT LightVcl.Internet.Download.Indy;

{=============================================================================================================
   !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
   !!!
   !!!   THIS WHOLE UNIT IS TO BE DELETED - use LightCore.Download.pas
   !!!
   !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
   No program calls it. LightCore.Download.pas does the same job and is safer:
     - This unit accepts a false HTTPS certificate. LightCore.Download.pas refuses it.
     - This unit waits for ever when the server stops sending.
   Do not use this unit in new code.
=============================================================================================================}

{-------------------------------------------------------------------------------------------------------------
   Gabriel Moraru
   2026.12.24
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt

   DOWNLOAD A FILE FROM INTERNET Indy
   If you add it to your project, it will drag in the whole Indy and the compilation will be slower.

------------------------------------------------------------------------------------------------------------------------

  Features:
    + The CPU does not go to 100% as in the case of WinInet
    + The GUI does not freeze because I use IDAntiFreeze

  Issues:
    - For HTTPS connections it needs 2 external DLLs: libeay32.dll & ssleay32.dll
    - DownloadFile does not check the HTTPS certificate of the server (SSLOptions.VerifyMode is empty), so it accepts the file from an impostor too. LightCore.Download.pas refuses a bad certificate.
    - Size: DON'T ADD IT TO CUBIC-PACKAGE because it will add Indy to all projects and the compilation will be slow !!!!!

  Alternatives:
     LightCore.Download.pas
     HTTPGet.pas
     UrlMon       -  UrlMon.UrlDownloadToFile (nil, <url>, <file destination path (PChar)>, 0, nil);  UrlMon.pas is only an interface to the Microsoft UrlMon.dll and it ships with Delphi (\delphi6\source\rtl\Win\UrlMon.pas). Thread safety unknown.
     TDownLoadURL.ExecuteTarget in Vcl.ExtActns.pas   it can also be threaded -> https://stackoverflow.com/questions/3187446/the-connection-does-not-timeout-while-using-indy

  Documentation:
    A threaded download is already written in TPhastTask.Start, in c:\Projects\Biology\!BioControl Lib\Pipe\Phast.pas

-------------------------------------------------------------------------------------------------------------}
INTERFACE

USES
   Winapi.Windows, System.SysUtils, Vcl.Forms, System.Classes,
   IdBaseComponent, IdTCPClient, IdHTTP, vcl.IdAntiFreeze;

TYPE
  TSendThread = class(TThread)
  private
    Indy: TIdHTTP;
  protected
    procedure Execute; override;
  public
    URL: String;
    ErrorMsg: string;
    DestFile: string;
    constructor Create; reintroduce;
    destructor Destroy; override;
  end;

function DownloadFile   (CONST URL, Referer, DestinationFile: string; OUT ErrorMsg: String): Boolean;         { Downloads file using Indy with HTTPS support. Streams directly to disk. }

function DownloadThread (CONST URL, DestinationFile: string; OUT ErrorMsg: String): Boolean;                  { WARNING: Blocks GUI! Uses RAM. No HTTPS support. }
function DownloadThread2(CONST URL, DestinationFile: string; OUT ErrorMsg: String): Boolean;                  { Threaded download. App won't close until done. No HTTPS support. }
    

IMPLEMENTATION

USES
     IdGlobal,
     IdAntiFreezeBase,
     IdSSLOpenSSL,
     IdIOHandler,
     IdIOHandlerSocket,
     IdIOHandlerStack,
     LightCore.IO;


{ Call it after Indy.Get. Raises when Get returned normally but the file did not arrive. Indy is silent in two such cases (IdHTTP.pas):
    - The server closed the connection before it sent all Content-Length bytes: TIdCustomHTTP.ReadResult swallows EIdConnClosedGracefully.
      A chunked answer is not checked here: Indy ignores its Content-Length and raises when the last chunk is missing.
    - The server redirects RedirectMaximum times (a redirect loop): TIdHTTPProtocol.ProcessResponse gives up and discards the body. }
procedure checkResponse(Indy: TIdHTTP; ReceivedBytes: Int64);
begin
  if (Indy.ResponseCode div 100) <> 2
  then raise EReadError.Create('Download failed: '+ Indy.ResponseText);

  if Indy.Response.HasContentLength
  AND (Pos('chunked', LowerCase(Indy.Response.TransferEncoding)) = 0)
  AND (ReceivedBytes < Indy.Response.ContentLength)
  then raise EReadError.Create('Download incomplete: '+ IntToStr(ReceivedBytes)+ ' of '+ IntToStr(Indy.Response.ContentLength)+ ' bytes received');
end;


{ Streams URL to DestFile.
  The bytes go to a temporary file in the same folder, which replaces DestFile only after the whole file arrived: a failed download leaves an older DestFile untouched and no partial file behind.
  The temporary file has a random name (3F2504E0.part), because <DestFile>.part can be a file of the user (an unfinished download of another program) or of a second download to the same DestFile.
  Never raises for a failed download or a file that cannot be written: returns FALSE and the reason in ErrorMsg. }
function getToFile(Indy: TIdHTTP; CONST URL, DestFile: string; OUT ErrorMsg: string): Boolean;
VAR
  Stream: TFileStream;
  FullName, PartFile: string;
begin
  Result:= FALSE;
  ErrorMsg:= '';
  FullName:= ExpandFileName(DestFile);      { Now, because the current folder can change during the download (a file dialog, for example) }
  PartFile:= '';

  TRY
    { The RTL version: ExtractFilePath of LightCore.IO returns '' for a file name with an invalid character, which would put the temporary file in the current folder }
    PartFile:= System.SysUtils.ExtractFilePath(FullName) + Copy(TGUID.NewGuid.ToString, 2, 8) + '.part';      { ToString starts with a brace, then 8 hexadecimal digits }
    Stream:= TFileStream.Create(PartFile, fmCreate);
    TRY
      TRY
        Indy.Get(URL, Stream);  // To return a string instead, use: Result := Indy.Get(URL);
        checkResponse(Indy, Stream.Size);
        Result:= TRUE;
      EXCEPT
        on E: Exception
         DO ErrorMsg:= E.Message + ' (' + IntToStr(Indy.ResponseCode) + ')';
      END;
    FINALLY
      FreeAndNil(Stream);
    END;
  EXCEPT
    on E: Exception DO
      begin
        Result:= FALSE;
        ErrorMsg:= 'Failed to create file: ' + E.Message;
      end;
  END;

  { The stream is closed here: Windows cannot move an open file }
  if Result AND NOT AtomicReplaceFile(PartFile, FullName) then
    begin
      Result:= FALSE;
      ErrorMsg:= 'Cannot write file: ' + FullName;
    end;

  if NOT Result
  then TryDeleteFile(PartFile);
end;


{ Downloads a file from the internet using Indy with HTTPS/SSL support.
  Streams directly to disk (see getToFile), suitable for files of any size.

  Parameters:
    URL             - The URL to download from (supports HTTP and HTTPS)
    Referer         - Optional referer header (pass empty string if not needed)
    DestinationFile - Full path where the file will be saved
    ErrorMsg        - Returns error description if download fails

  Similar example: https://stackoverflow.com/questions/2184473/download-a-file-from-internet-programmatically-with-an-progress-event-using-delp

  The HttpWork event handler could be something like:
    procedure TFormMain.HttpWork(ASender: TObject; AWorkMode: TWorkMode; AWorkCount: Int64);
    begin
      var Http := TIdHTTP(ASender);
      if (Pos('chunked', LowerCase(Http.Response.TransferEncoding)) = 0) AND (Http.Response.ContentLength > 0)
      then MemoOutput.Lines.Add('Downloaded  '+ IntToStr(100*AWorkCount div ContentLength)+ '%');
    end;
}
function DownloadFile(CONST URL, Referer, DestinationFile: string; OUT ErrorMsg: String): Boolean;
VAR
  Indy: TIDHTTP;
  IDAntiFreeze: TIDAntiFreeze;
  IOHandler: TIdSSLIOHandlerSocketOpenSSL;
begin
  Assert(URL <> '', 'DownloadFile: URL is empty');
  Assert(DestinationFile <> '', 'DownloadFile: DestinationFile is empty');

  ErrorMsg:= '';
  { NIL-init + create inside TRY: a constructor that raises would otherwise leak the objects created before it. }
  Indy:= NIL;
  IOHandler:= NIL;
  IDAntiFreeze:= NIL;
  TRY
    Indy:= TIDHTTP.Create(NIL);
    IOHandler:= TIdSSLIOHandlerSocketOpenSSL.Create(NIL);

    { An application may have only one antifreeze: TIdAntiFreeze.Create raises EIdException if one exists already (on a form, or in an outer DownloadFile
      when the user starts a second download). Indy then uses that one. In a worker thread Indy ignores the antifreeze (TIdAntiFreezeBase.ShouldUse). }
    if InMainThread AND (GAntiFreeze = NIL)
    then IDAntiFreeze:= TIDAntiFreeze.Create(NIL);

    IOHandler.MaxLineAction := maException;
    IOHandler.SSLOptions.SSLVersions := [sslvTLSv1, sslvTLSv1_1, sslvTLSv1_2];

    Indy.ConnectTimeout          := 0;                   { Indy default value: zero }
    Indy.ReadTimeout             := -1;                  { Indy default value: -1 }
    Indy.HandleRedirects         := TRUE;                { http://stackoverflow.com/questions/4549809/indy-idhttp-how-to-handle-page-redirects }
    Indy.AllowCookies            := FALSE;
    Indy.Request.UserAgent       := 'Mozilla/4.0';
    Indy.Request.Connection      := 'Keep-Alive';
    Indy.Request.ProxyConnection := 'Keep-Alive';
    Indy.Request.CacheControl    := 'no-cache';
    Indy.IOHandler               := IOHandler;
    if Referer <> ''
    then Indy.Request.Referer    := Referer;
    /// Indy.OnWork:= HttpWork;

    Result:= getToFile(Indy, URL, DestinationFile, ErrorMsg);
  FINALLY
    FreeAndNil(IDAntiFreeze);
    FreeAndNil(IOHandler);
    FreeAndNil(Indy);
  END;
end;









{------------------------------------------------------------------------------------------------------------}









{ WARNING: This function blocks the GUI until download finishes!
  Consider using DownloadFile with TIdAntiFreeze instead.
  Only suitable for small files because the whole download will be saved to RAM before writing it to disk.
  Does NOT support HTTPS - use DownloadFile for HTTPS URLs. }
function DownloadThread(CONST URL, DestinationFile: string; OUT ErrorMsg: String): Boolean;
VAR
  Stream: TMemoryStream;
  Indy: TIDHTTP;
begin
  Assert(URL <> '', 'DownloadThread: URL is empty');
  Assert(DestinationFile <> '', 'DownloadThread: DestinationFile is empty');

  ErrorMsg:= '';
  Stream:= NIL;
  Indy:= TIDHTTP.Create(NIL);
  TRY
    Indy.ConnectTimeout          := 0;                                      { Indy default value: 0 }
    Indy.ReadTimeout             := -1;                                     { Indy default value: -1 }
    Indy.HandleRedirects         := TRUE;                                   { http://stackoverflow.com/questions/4549809/indy-idhttp-how-to-handle-page-redirects }
    Indy.AllowCookies            := FALSE;
    Indy.Request.UserAgent       := 'Mozilla/4.0';
    Indy.Request.Connection      := 'Keep-Alive';
    Indy.Request.ProxyConnection := 'Keep-Alive';
    Indy.Request.CacheControl    := 'no-cache';

    Stream:= TMemoryStream.Create;
    TRY
      Indy.Get(URL, Stream);
      checkResponse(Indy, Stream.Size);
      Stream.SaveToFile(DestinationFile);
      Result:= TRUE;
    EXCEPT
      On E: Exception do
        begin
          Result:= FALSE;
          ErrorMsg:= E.Message + ' (' + IntToStr(Indy.ResponseCode) + ')';
        end;
    END;
  FINALLY
    FreeAndNil(Stream);
    FreeAndNil(Indy);
  END;
end;






(*

THIS WILL WORK!

VAR
  aThread: TThread;
begin
 aThread := TThread.CreateAnonymousThread(
     procedure()
     VAR strHtml: string;
     begin
      strHtml := IdHttp1.Get( 'http://www.marcocantu.com' );
      aThread.Synchronize(aThread,
        procedure()
        begin
          memo1.Lines.Add(Copy (strHtml, 1, 200));
        end);
      end);
 aThread.Start;
end;




variant:

function DownloadThread(CONST aSourceURL: string; CONST aDestFileName: string; OUT ErrorMsg: String): Boolean;
begin
  // This will start an anonymous thread to download the string content from the list of URLs
  TThread.CreateAnonymousThread(
     procedure
     var
       LUrl: string;
     begin
         Result:= DownloadThread_(aSourceURL, aDestFileName, ErrorMsg);   // DownloadString will be executed asynchronously
         {
         // Safely update the GUI using TThread.Synchronize or TThread.Queue
         TThread.Synchronize(nil,
           procedure
           begin
             memo1.Lines.Text := memo1.Lines.Text + LResult;
           end
         ); }
     end
  ).Start;
end;

*)


constructor TSendThread.Create;
begin
  inherited Create(True);
  FreeOnTerminate:= FALSE;        //If you want to use a loop to wait for the thread to finish, without blocking the UI, set FreeOnTerminate= false

  Indy := TIdHTTP.Create;
  Indy.ConnectTimeout          := 0;                                      { Indy default value: 0 }
  Indy.ReadTimeout             := -1;                                     { Indy default value: -1 }
  Indy.HandleRedirects         := TRUE;                                   { http://stackoverflow.com/questions/4549809/indy-idhttp-how-to-handle-page-redirects }
  Indy.AllowCookies            := FALSE;
  Indy.Request.UserAgent       := 'Mozilla/4.0';
  Indy.Request.Connection      := 'Keep-Alive';
  Indy.Request.ProxyConnection := 'Keep-Alive';
  Indy.Request.CacheControl    := 'no-cache';
end;


destructor TSendThread.Destroy;
begin
  FreeAndNil(Indy);
  inherited;
end;


procedure TSendThread.Execute;
begin
  getToFile(Indy, URL, DestFile, ErrorMsg);
end;




{ Downloads a file in a background thread while keeping the UI responsive.
  WARNING: The application won't close until the download is complete!
  Uses MsgWaitForMultipleObjects to pump messages while waiting.
  Does NOT support HTTPS - use DownloadFile for HTTPS URLs. }
function DownloadThread2(CONST URL: string; CONST DestinationFile: string; OUT ErrorMsg: String): Boolean;
VAR
   Thread: TSendThread;
   ThreadHandle: THandle;
CONST
  bWaitAll = FALSE;  { Explanation: https://blogs.msdn.microsoft.com/larryosterman/2004/06/02/things-you-shouldnt-do-part-4-msgwaitformultipleobjects-is-a-very-tricky-api/ }
begin
  Assert(URL <> '', 'DownloadThread2: URL is empty');
  Assert(DestinationFile <> '', 'DownloadThread2: DestinationFile is empty');

  Result:= FALSE;
  ErrorMsg:= '';

  Thread:= TSendThread.Create;
  TRY
    Thread.URL:= URL;
    Thread.DestFile:= DestinationFile;
    Thread.Start;

    ThreadHandle:= Thread.Handle;
    REPEAT
      if Thread.Terminated
      then EXIT(FALSE);

      case MsgWaitForMultipleObjects(1, ThreadHandle, bWaitAll, INFINITE, QS_ALLINPUT) of
        WAIT_OBJECT_0:
         begin
          ErrorMsg:= Thread.ErrorMsg;  // Retrieve error message from thread after completion
          Result:= ErrorMsg = '';
          EXIT;
         end;
        WAIT_OBJECT_0+1: Application.ProcessMessages;  // Process UI messages to keep app responsive
        WAIT_FAILED:     RaiseLastOSError;
      else
        Break;
      end;
    UNTIL FALSE;

    ErrorMsg:= Thread.ErrorMsg;
  FINALLY
    FreeAndNil(Thread);
  END;
end;





end.


  
