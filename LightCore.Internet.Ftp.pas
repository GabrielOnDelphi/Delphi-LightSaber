UNIT LightCore.Internet.Ftp;

{-------------------------------------------------------------------------------------------------------------
   FTP support (platform-agnostic).
   Date: 2026.12.27

   Uses Indy (IdFTP). LightCore.dpk already requires IndySystem, IndyCore and IndyProtocols, so this unit adds no new package dependency.
   Don't forget to let the program through the firewall.
--------------------------------------------------------------------------------------------------------------
   TFTPDetails - FTP account configuration record
     Holds one FTP deployment target: server, credentials, remote directory, the site's public URL, and an
     AccountName for shared-hosting subfolders (e.g. 000webhost). Serialized with TLightStream.
     Backward compatibility is mandatory: do NOT reorder the fields or change the serialization layout, because
     callers persist the record (e.g. Stormy's .thunder file).

   TFtpUploader - operations over an already-connected TIdFTP
     UploadFolder     - upload LocalDir (and all its files and subfolders) into RemoteDir, creating it if missing.
     PutFile          - upload one file into the current FTP folder. A refusal of the server raises EFtpFileRefused, which names the file.
     ChangeDirForce   - change into a sub-folder of the current folder, creating it if missing.
     NavigateTo       - walk into a 'deep path' (one or more folders), creating each folder along the way.
     DirectoryExists  - report whether a directory exists in the current FTP folder.
     ChangeDir, ChangeDirUp, CurrentDir, ListDir, GetFile, FileSize, DeleteFile, RemoveDir
                      - the same commands as in TIdFTP, but they survive a lost connection (below).

     After a lost connection
       StartAutoReconnect switches this on, StopAutoReconnect switches it off. It is off until the caller asks for it.
       While it is on, an action whose connection was closed by the server or by the network connects again (TIdFTP.Connect: the same host, login and TLS settings, so the certificate is checked again),
       goes back to the remote folder of before, and runs once more. An interrupted file is sent whole again.
       - Only a lost connection does this (isConnectionLost). A refused login, certificate, file or folder raises as always.
       - One action runs at most MaxTries times (more with Patience, below). Then the last exception goes to the caller, the session is closed, and the uploader connects no more (until the next StartAutoReconnect).
       - An append (PutFile with Append) never runs twice: a part of the file may already be in the remote file.
       - After a new connection the server must report exactly the folder of before. If not, EFtpError is raised, and nothing is sent or deleted.
       - Move through the remote folders only with the routines of this class, never with TIdFTP.ChangeDir: the uploader remembers the folder.
       - The caller's StopAutoReconnect comes before its own Disconnect. So a user who cancels is not connected again.

     Patience (off by default)
       For a long upload with nobody at the PC. An action whose connection is lost is then tried again until its waits add up to Patience (ms), instead of MaxTries times.
       - The first new connection comes at once, then after 3 s, 6 s, 12 s and so on, at most 60 s. Only the waits count, not the tries themselves. An action that succeeds starts the count again.
       - Also a silent server, a network that is down, a server name that is not found, reply 425, a cut TLS handshake and a server with too many clients (IsTooManyClients) count as a lost connection (isLost).
         An error that this unit does not know goes to OnIsLost.
       - A refused login, certificate, folder or file still raises at once, and an append still never runs twice.
       - OnProgress says each second how long the wait still is. StopAutoReconnect ends the wait within a quarter of a second.

     The uploader borrows the TIdFTP - it does NOT own it; the caller keeps full control of the connection lifecycle (Connect / Disconnect / status).
     The one thing the uploader sets on it: TransferTimeout, when the caller left it at 0 (see DataStallLimit).
     Before UploadFolder, the caller must have the TIdFTP connected with TransferType = ftBinary.

     Errors propagate as exceptions (Indy's own EId* on a failed FTP command, or EFtpError) rather than showing a dialog, so the unit needs no GUI.
     The caller turns the exception into whatever UI it wants.
     Assign OnProgress to receive textual progress.
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
   System.SysUtils, System.Classes, IdFTP, IdFTPCommon, IdReplyRFC, LightCore.StreamBuff;

TYPE
 TFTPDetails= record
   Server    : string;
   RemoteDir : string;
   User      : string;
   Parola    : string;
   Passive   : Boolean;
   OnlineAdr : string;
   AccountName: string;      { The name of the sub-folder where website is stored for each 000webhost user (using the Demo 000webhost account). If '' then no account was yet created }
   procedure Clear;
   procedure Read (Stream: TLightStream);
   procedure Write(Stream: TLightStream);
  end;

 PFTPDetails= ^TFTPDetails;


 TFtpProgressEvent = procedure(const Msg: string) of object;
 TFtpIsLostEvent   = function (E: Exception): Boolean of object;
 TFtpAction = reference to procedure(Repeated: Boolean);  { Repeated: an earlier try ended with a lost connection, so the server may have done the work already }

 EFtpError = class(Exception);

 { The server answered and refused one file (TFtpUploader.PutFile). Still an EIdReplyRFCError with the code of the server, so a caller that knows that class needs no change }
 EFtpFileRefused = class(EIdReplyRFCError)
  public
    FileName: string;                                     { Without a path }
  end;


 TFtpUploader = class(TObject)
  private
    FFtp: TIdFTP;                                         { Borrowed, NOT owned }
    FOnProgress: TFtpProgressEvent;
    FOnReconnect: TFtpProgressEvent;
    FOnIsLost: TFtpIsLostEvent;
    FAutoReconnect: Boolean;
    FBusy: Boolean;
    FLost: Boolean;                                       { The connection was lost: the next action connects again first }
    FGaveUp: Boolean;                                     { The uploader could not connect again, and closed the session }
    FDir: string;                                         { The current remote folder as the server names it. Kept only while FAutoReconnect is TRUE }
    FTransferType: TIdFTPTransferType;                    { The transfer type at StartAutoReconnect }
    procedure DoProgress(const Msg: string);
    procedure run(const Action: TFtpAction; MayRepeat: Boolean= TRUE);
    procedure reconnect(Pause: Cardinal; const Reason: string);
    function  pauseBefore(TryNo: Integer; Waited: Cardinal): Cardinal;      { ms }
    procedure waitPatiently(Pause: Cardinal; const Lost: string);
    function  isLost(E: Exception): Boolean;
    procedure closeSocket;
    procedure giveUp;
    procedure rememberDir;
    function  listed(const Name: string; FoldersOnly, IgnoreCase: Boolean): Boolean;
  protected
    procedure doze(Ms: Integer); virtual;                 { A part of a wait between two tries. The window of the program goes on to answer }
  public
    Patience: Cardinal;                                   { ms. How long one action waits for a lost connection, all its waits added up. 0 (the default) = at most MaxTries tries and one short wait. See "Patience" in the unit header }
    constructor Create(aFtp: TIdFTP);
    procedure StartAutoReconnect;                         { Call it when the session is open }
    procedure StopAutoReconnect;
    procedure UploadFolder    (const LocalDir, RemoteDir, Filter: string);   {todo 1: report a percentage via OnProgress, not just per-file text }
    procedure PutFile         (const LocalFile, RemoteName: string; Append: Boolean= FALSE);
    procedure GetFile         (const RemoteName: string; Dest: TStream);
    procedure ChangeDirForce  (const SubDir: string);
    procedure ChangeDir       (const Dir: string);
    procedure ChangeDirUp;
    procedure NavigateTo      (const RemotePath: string);
    function  DirectoryExists (const Dir: string): Boolean;
    function  CurrentDir: string;
    procedure ListDir;                                    { The result is in Ftp.DirectoryListing }
    function  FileSize        (const RemoteName: string): Int64;   { -1 when the server gives no size }
    procedure DeleteFile      (const RemoteName: string);
    procedure RemoveDir       (const RemoteName: string);
    property  Ftp: TIdFTP read FFtp;
    property  Busy: Boolean read FBusy;                   { TRUE while an action runs that may connect again. A "disconnected" status of TIdFTP is then not the end of the session }
    property  Reconnecting: Boolean read FLost;           { TRUE from a lost connection until the new session is back in the folder of before. FALSE after StopAutoReconnect }
    property  OnProgress: TFtpProgressEvent read FOnProgress write FOnProgress;
    property  OnIsLost: TFtpIsLostEvent read FOnIsLost write FOnIsLost;              { Asked only with Patience, about an exception that this unit does not know (an error of the TLS library). TRUE = the connection is lost, try again }
    property  OnReconnect: TFtpProgressEvent read FOnReconnect write FOnReconnect;   { One line for each new connection, before it is made }
  end;


function IsTooManyClients(E: Exception): Boolean;          { TRUE for the reply 530 of a server that takes no more connections now. The code is that of a wrong password, but the login may be right, and a later try can work }


IMPLEMENTATION

USES
   IdFTPListParseUnix, IdFTPListParseWindowsNT,        { No call names them: each registers its list parser with Indy. Without a parser, DirectoryExists raises EIdFTPListParseError ("No FTP list parsers have been registered") on every server that does not offer MLSD }
   System.Math, IdFTPList, IdException, IdExceptionCore, IdStack, IdStackConsts, IdExplicitTLSClientServerBase, IdAntiFreezeBase, LightCore, LightCore.IO;



{-------------------------------------------------------------------------------------------------------------
   TFtpUploader
-------------------------------------------------------------------------------------------------------------}

CONST
  { How long one read or write on the data connection (a folder listing, a file) may stand still, in ms.
    It limits a stall, not the whole transfer: a big file on a slow line runs as long as bytes move.
    60 seconds = the limit that TIdFTP gives its control connection (ReadTimeout in IdFTP.pas).
    On an encrypted data connection without a limit, Indy lets one read or write stand still for 30 seconds (IdSSLOpenSSL.pas), so 60 seconds cut off no upload that works without this limit.
    A folder listing that sends nothing ends after 3 limits in a row: this one, then two times ReadTimeout, because TIdFTP still waits for the final reply (FinalizeDataOperation) and for the answer to its TYPE command. }
  DataStallLimit= 60000;

  MaxTries      = 3;                                    { How often one action runs, the first try included }
  ReconnectPause= 3000;                                  { ms. The wait before the last try. The first new connection comes at once }
  LongestPause  = 60000;                                 { ms. With Patience the waits grow from ReconnectPause up to this }


constructor TFtpUploader.Create(aFtp: TIdFTP);
begin
 inherited Create;
 Assert(aFtp <> NIL, 'TFtpUploader needs a valid TIdFTP!');
 FFtp:= aFtp;

 if FFtp.TransferTimeout <= 0                            { The default of TIdFTP. It means: wait for ever. A server that opens the data connection and then sends nothing would block the caller without end }
 then FFtp.TransferTimeout:= DataStallLimit;
end;


procedure TFtpUploader.DoProgress(const Msg: string);
begin
 if Assigned(FOnProgress)
 then FOnProgress(Msg);
end;


{-------------------------------------------------------------------------------------------------------------
   AFTER A LOST CONNECTION
-------------------------------------------------------------------------------------------------------------}

procedure TFtpUploader.StartAutoReconnect;
begin
 FLost  := FALSE;
 FGaveUp:= FALSE;
 FTransferType := FFtp.TransferType;
 FDir          := FFtp.RetrieveCurrentDir;
 FAutoReconnect:= TRUE;
end;


procedure TFtpUploader.StopAutoReconnect;
begin
 FAutoReconnect:= FALSE;
 FLost         := FALSE;
 FGaveUp       := FALSE;
end;


{ TRUE when E says that the control connection is gone. RFC 959: 421 = the server closes the control connection, 426 = connection closed, transfer aborted.
  Connecting: E comes from a new connection. Then a server that cannot be reached for a moment is worth one more try too.
  A server that is only silent (EIdReadTimeout) is no lost connection }
function isConnectionLost(E: Exception; Connecting: Boolean): Boolean;
VAR Code: Integer;
begin
 if E is EIdReplyRFCError then
  begin
   Code:= EIdReplyRFCError(E).ErrorCode;
   EXIT((Code = 421) OR (Code = 426));
  end;

 if E is EIdSocketError then
  begin
   Code:= EIdSocketError(E).LastError;
   Result:= (Code = Id_WSAENETRESET)
         OR (Code = Id_WSAECONNABORTED)
         OR (Code = Id_WSAECONNRESET);
   if Connecting AND NOT Result
   then Result:= (Code = Id_WSAETIMEDOUT)
              OR (Code = Id_WSAECONNREFUSED)
              OR (Code = Id_WSAENETDOWN)
              OR (Code = Id_WSAENETUNREACH)
              OR (Code = Id_WSAEHOSTUNREACH);
   EXIT;
  end;

 Result:= (E is EIdConnClosedGracefully)
       OR (E is EIdClosedSocket)
       OR (E is EIdNotConnected)
       OR (Connecting AND (E is EIdConnectTimeout));
end;


{ ProFTPD: "530 Sorry, the maximum number of allowed clients (5) are already connected." The texts differ from limit to limit, but all of them hold "maximum number":
  http://www.proftpd.org/docs/modules/mod_auth.html .
  Pure-FTPd answers 421 there, which is a lost connection (isConnectionLost): https://github.com/jedisct1/pure-ftpd/blob/master/src/ftpd.c }
function IsTooManyClients(E: Exception): Boolean;
begin
 Result:= (E is EIdReplyRFCError)
      AND (EIdReplyRFCError(E).ErrorCode = 530)
      AND (Pos('maximum number', LowerCase(E.Message)) > 0);
end;


{ isConnectionLost, and with Patience also what passes when nobody does anything: a server that is silent, the PC without a network or without a name server, a TLS handshake that was cut off,
  reply 425 (the server cannot open the data connection now), a server with too many clients: it can still count the connection that was just lost }
function TFtpUploader.isLost(E: Exception): Boolean;
VAR Code: Integer;
begin
 Result:= isConnectionLost(E, FLost OR (Patience > 0));
 if Result OR (Patience = 0) then EXIT;

 if E is EIdReplyRFCError
 then EXIT((EIdReplyRFCError(E).ErrorCode = 425) OR IsTooManyClients(E));

 if E is EIdSocketError then
  begin
   Code:= EIdSocketError(E).LastError;                   { Any other code is a fault of the program, such as WSAENOTSOCK }
   EXIT((Code = Id_WSAEHOSTDOWN)
     OR (Code = Id_WSAEADDRNOTAVAIL)
     OR ((Code >= 11001) AND (Code <= 11004)));          { The name of the server is not found: WSAHOST_NOT_FOUND, WSATRY_AGAIN, WSANO_RECOVERY, WSANO_DATA (Winapi.WinSock2.pas). IdStackConsts has no name for them }
  end;

 Result:= (E is EIdReadTimeout)
       OR (E is EIdConnectException)
       OR (E is EIdTLSClientTLSHandShakeFailed)
       OR (Assigned(FOnIsLost) AND FOnIsLost(E));
end;


{ Every FTP command of this class goes through here. Action starts in the remote folder FDir, also when it runs again.
  With MayRepeat = FALSE a lost connection raises at once, and only the next action connects again }
procedure TFtpUploader.run(const Action: TFtpAction; MayRepeat: Boolean= TRUE);
VAR
   Tries: Integer;
   Pause, Waited: Cardinal;                               { ms. Waited: all waits of this action. The time of the tries themselves is not in it }
   Started: Boolean;                                      { Action ran at least once }
   Reason: string;
begin
 if NOT FAutoReconnect then
  begin
   Action(FALSE);
   EXIT;
  end;

 Tries  := 0;
 Waited := 0;
 Started:= FALSE;
 Reason := '';
 FBusy  := TRUE;
 TRY
   WHILE TRUE DO
    begin
     Inc(Tries);
     TRY
       if FLost then
        begin
         Pause := pauseBefore(Tries, Waited);
         Waited:= Waited+ Pause;
         reconnect(Pause, Reason);
        end;
       if Started
       then Action(TRUE)
       else
        begin
         Started:= TRUE;
         Action(FALSE);
        end;
       EXIT;
     EXCEPT
       on E: Exception do
        begin
         if NOT FAutoReconnect then RAISE;                { The user closed the session, or the certificate of a data connection was refused }

         if NOT isLost(E) then
          begin
           if FLost
           then giveUp;                                   { The new connection was refused, or it did not reach the folder }
           RAISE;
          end;

         FLost:= TRUE;
         if Started AND NOT MayRepeat then RAISE;
         if ((Patience = 0) AND (Tries >= MaxTries))
         OR ((Patience > 0) AND (Waited >= Patience)) then
          begin
           giveUp;
           RAISE;
          end;
         Reason:= E.Message;
        end;
     END;
    end;
 FINALLY
   FBusy:= FALSE;
 END;
end;


{ Raises when the session is not back in FDir. FLost is then still TRUE.
  It walks as NavigateTo does, one folder at a time from the root, but it creates no folder }
procedure TFtpUploader.reconnect(Pause: Cardinal; const Reason: string);
VAR
   Lost, Msg, Folder, Found: string;
begin
 Lost:= 'The connection to the FTP server was lost';
 if Reason <> ''
 then Lost:= Lost+ ' ('+ Trim(StringReplace(Reason, CRLF, ' ', [rfReplaceAll]))+ ')';
 if (Patience = 0) OR (Pause = 0)
 then Msg:= Lost+ '. Connecting again, to go on in the folder '+ FDir
 else Msg:= Lost+ '. Connecting again in '+ IntToStr(Pause DIV 1000)+ ' s, to go on in the folder '+ FDir;
 DoProgress(Msg);
 if Assigned(FOnReconnect)
 then FOnReconnect(Msg);

 closeSocket;
 if Patience = 0 then
  begin
   if Pause > 0
   then doze(Pause);
  end
 else waitPatiently(Pause, Lost);
 if NOT FAutoReconnect
 then RAISE EFtpError.Create('The FTP session was closed.');

 FFtp.Connect;
 if NOT FAutoReconnect then                               { The user closed the session meanwhile }
  begin
   closeSocket;
   RAISE EFtpError.Create('The FTP session was closed.');
  end;
 FFtp.TransferType:= FTransferType;                       { TIdFTP.List switches to ASCII and back. When the connection dies in between, TIdFTP can stay in ASCII, which damages binary files }

 FFtp.ChangeDir('/');
 for Folder in FDir.Split(['/']) DO
   if Folder <> ''
   then FFtp.ChangeDir(Folder);
 Found:= FFtp.RetrieveCurrentDir;
 if Found <> FDir
 then RAISE EFtpError.Create('After a new connection the FTP server is in the folder "'+ Found+ '", not in "'+ FDir+ '".');
 FLost:= FALSE;
 if Patience > 0
 then DoProgress('Connected to the FTP server again. Going on in the folder '+ FDir);    { Replaces the last text of the wait }
end;


{ Without Patience: ReconnectPause before the last try, else 0. With Patience: 0 before the first new connection, then ReconnectPause, doubled each time up to LongestPause, and never more than what is left of Patience }
function TFtpUploader.pauseBefore(TryNo: Integer; Waited: Cardinal): Cardinal;
VAR i: Integer;
begin
 if Patience = 0 then
   if TryNo >= MaxTries
   then EXIT(ReconnectPause)
   else EXIT(0);

 if TryNo <= 2 then EXIT(0);
 Result:= ReconnectPause;
 for i:= 4 to TryNo DO
   if Result < LongestPause
   then Result:= Result* 2;
 Result:= Min(Min(Result, LongestPause), Patience- Waited);
end;


{ Waits in short parts, so that StopAutoReconnect ends the wait at once. Counts the parts and not the clock: the hours of a PC that slept use up no Patience }
procedure TFtpUploader.waitPatiently(Pause: Cardinal; const Lost: string);
CONST Part = 250;
VAR Rest, Seconds, Shown: Cardinal;
begin
 Rest := Pause;
 Shown:= 0;
 WHILE (Rest > 0) AND FAutoReconnect DO
  begin
   Seconds:= (Rest+ 999) DIV 1000;
   if Seconds <> Shown
   then DoProgress('Waiting for the FTP server: next try in '+ IntToStr(Seconds)+ ' s. '+ Lost);
   Shown:= Seconds;
   doze(Min(Rest, Part));
   Rest:= Rest- Min(Rest, Part);
  end;
end;


procedure TFtpUploader.doze(Ms: Integer);
begin
 TIdAntiFreezeBase.Sleep(Ms);
end;


{ TIdIOHandler.Close keeps the input buffer, and TIdFTP.Connected reads TRUE on a closed socket while that buffer holds bytes. TIdFTP.Connect would then raise EIdAlreadyConnected }
procedure TFtpUploader.closeSocket;
begin
 if (FFtp.IOHandler <> NIL) AND (FFtp.IOHandler.InputBuffer <> NIL)
 then FFtp.IOHandler.InputBuffer.Clear;
 FFtp.Disconnect(FALSE);
end;


procedure TFtpUploader.giveUp;
begin
 closeSocket;
 FAutoReconnect:= FALSE;
 FGaveUp       := TRUE;
end;


{ Called inside an action, after a step into another folder }
procedure TFtpUploader.rememberDir;
begin
 if FAutoReconnect
 then FDir:= FFtp.RetrieveCurrentDir;
end;




{-------------------------------------------------------------------------------------------------------------
   FTP COMMANDS
-------------------------------------------------------------------------------------------------------------}

{ Asks for a listing of the current remote folder. Not through run: an action calls it }
function TFtpUploader.listed(const Name: string; FoldersOnly, IgnoreCase: Boolean): Boolean;
VAR
  k: Integer;
  Item: TIdFTPListItem;
begin
 { One listing, read name + type from the SAME parsed record.
   Two separate listings (LIST/MLSD + NLST) cannot be matched by index: they are independent server commands with no shared order or membership (MLSD returns './..', NLST usually does not), so the dir/file flag and the name could describe different entries.
   Indy's DirectoryListing carries both FileName and ItemType per item; List() clears it before filling, so no stale entries. }
 Result := False;
 FFtp.List('', True);
 for k := 0 to FFtp.DirectoryListing.Count - 1 do
  begin
   Item := FFtp.DirectoryListing.Items[k];
   if  ((Item.ItemType = ditDirectory) or not FoldersOnly)
   and (Item.FileName <> '.')
   and (Item.FileName <> '..')
   and ((Item.FileName = Name) or (IgnoreCase and SameText(Item.FileName, Name)))
   then EXIT(True);
  end;
end;


function TFtpUploader.DirectoryExists(const Dir: string): Boolean;
VAR Found: Boolean;
begin
 run(procedure(Repeated: Boolean)
     begin
      Found:= listed(Dir, TRUE, TRUE);
     end);
 Result:= Found;
end;


procedure TFtpUploader.ChangeDirForce(const SubDir: string);
begin
 run(procedure(Repeated: Boolean)
     begin
      if NOT listed(SubDir, TRUE, TRUE)                  { Asked again after a lost connection: the server may have created the folder already }
      then FFtp.MakeDir(SubDir);

      FFtp.ChangeDir(SubDir);                            { ChangeDir issues CWD and raises on any non-2xx reply, so a failed change cannot pass silently - no extra verify needed }
      rememberDir;
     end);
end;


procedure TFtpUploader.ChangeDir(const Dir: string);
begin
 run(procedure(Repeated: Boolean)
     begin
      FFtp.ChangeDir(Dir);
      rememberDir;
     end);
end;


{ Does nothing after the uploader gave up: the session is closed, so there is no folder to leave.
  A FINALLY of the caller climbs back with this routine, and an exception here would replace the one that says why the upload ended }
procedure TFtpUploader.ChangeDirUp;
begin
 if FGaveUp then EXIT;
 run(procedure(Repeated: Boolean)
     begin
      FFtp.ChangeDirUp;
      rememberDir;
     end);
end;


function TFtpUploader.CurrentDir: string;
VAR Dir: string;
begin
 run(procedure(Repeated: Boolean)
     begin
      Dir:= FFtp.RetrieveCurrentDir;
     end);
 Result:= Dir;
end;


procedure TFtpUploader.ListDir;
begin
 run(procedure(Repeated: Boolean)
     begin
      FFtp.List('', TRUE);
     end);
end;


function TFtpUploader.FileSize(const RemoteName: string): Int64;
VAR Size: Int64;
begin
 run(procedure(Repeated: Boolean)
     begin
      Size:= FFtp.Size(RemoteName);
      if FFtp.LastCmdResult.NumericCode = 421
      then FFtp.LastCmdResult.RaiseReplyError;           { TIdFTP.Size turns every refusal into -1, also this one, which announces the end of the connection }
     end);
 Result:= Size;
end;


procedure TFtpUploader.DeleteFile(const RemoteName: string);
begin
 run(procedure(Repeated: Boolean)
     begin
      if Repeated AND NOT listed(RemoteName, FALSE, FALSE) then EXIT;    { Deleted by the first try, whose answer was lost }
      FFtp.Delete(RemoteName);
     end);
end;


procedure TFtpUploader.RemoveDir(const RemoteName: string);
begin
 run(procedure(Repeated: Boolean)
     begin
      if Repeated AND NOT listed(RemoteName, FALSE, FALSE) then EXIT;    { As in DeleteFile }
      FFtp.RemoveDir(RemoteName);
     end);
end;


{ Writes from the current position of Dest on }
procedure TFtpUploader.GetFile(const RemoteName: string; Dest: TStream);
VAR Start: Int64;
begin
 Start:= Dest.Position;
 run(procedure(Repeated: Boolean)
     begin
      if Repeated then                                   { Drops the part that arrived before the connection was lost }
       begin
        Dest.Size    := Start;
        Dest.Position:= Start;
       end;
      FFtp.Get(RemoteName, Dest, FALSE);
     end);
end;


procedure TFtpUploader.NavigateTo(const RemotePath: string);   { RemotePath may be many folders deep, e.g. 'public_html/user/sitename/' }
VAR SubDir, Dir: string;
begin
 Dir := Convert2LinuxPath(RemotePath);
 if (Dir <> '') AND (Dir[1] = '/')
 then ChangeDir('/');                                    { ABSOLUTE path: anchor at the server root first. The segment walk below is relative to the CURRENT dir - on hosts whose FTP login dir is not '/' (a shared host may land in /domains/<a-site>/public_html) it would otherwise rebuild the whole chain via MakeDir inside the wrong folder. ChangeDir raises on refusal, so no folder is ever created in the wrong place. }

 for SubDir in Dir.Split(['/']) DO
   if SubDir <> ''                                       { Empty before a leading '/', after a trailing one and between two }
   then ChangeDirForce(SubDir);
end;


{ Uploads one file into the current FTP folder. A refusal of the server leaves as EFtpFileRefused, which knows the name of the file: the reply of the server ("550 Permission denied.") often does not say it }
procedure TFtpUploader.PutFile(const LocalFile, RemoteName: string; Append: Boolean= FALSE);
begin
 if Append AND FAutoReconnect
 then CurrentDir;                                        { An append never runs twice. So a connection that died before it is found, and made again, here }

 run(procedure(Repeated: Boolean)
     VAR Refused: EFtpFileRefused;
     begin
      TRY
        FFtp.Put(LocalFile, RemoteName, Append);         { Append = FALSE: STOR, which replaces the half file of an interrupted try }
      EXCEPT
        on E: EIdReplyRFCError DO
         begin
          Refused:= EFtpFileRefused.CreateError(E.ErrorCode, E.Message);
          Refused.FileName:= RemoteName;
          RAISE Refused;
         end;
      END;
     end, NOT Append);
end;


procedure TFtpUploader.UploadFolder(const LocalDir, RemoteDir, Filter: string);

   procedure uploadDir(dir: string);
   VAR
      sFile, SubDir: string;
      List: TStringList;
   begin
     { # Subfolders }
     List:= ListDirectoriesOf(dir, FALSE, FALSE);
     TRY
       for SubDir in List DO
        begin
         DoProgress('Uploading files from '+ dir+ SubDir+ PathDelim);
         ChangeDirForce(SubDir);
         TRY
           uploadDir(dir + SubDir + PathDelim);                      { Descend locally and remotely in lock-step. PathDelim (not literal '\') so the local path stays valid on POSIX, where ListDirectoriesOf/ListFilesOf return '/'-separated paths }
         FINALLY
           ChangeDirUp;                                              { Always climb back out, even if the recursion raised, so the connection is left at the same depth we entered. Otherwise a caller that reuses the (borrowed) TIdFTP after a failed upload would build a corrupted remote tree. }
         END;
        end;
     FINALLY
       FreeAndNil(List);
     END;

     { # Files }
     List:= ListFilesOf(dir, Filter, FALSE, FALSE);
     TRY
       for sFile in List DO
        begin
          Assert(sFile > '', 'File name should not be empty!');
          if FileExists(dir + sFile)
          then
           begin
            DoProgress('Uploading file: '+ sFile+ ' - '+ GetFileSizeFormat(dir + sFile));
            PutFile(dir + sFile, sFile);
           end
          else DoProgress('File not found! '+ sFile);
        end;
     FINALLY
       FreeAndNil(List);
     END;
   end;


VAR
   LDir: string;
begin
 Assert(FFtp.TransferType= ftBinary, 'FTP TransferType is not Binary!');

 { # Remote dir }
 if RemoteDir <> '' then
  begin
   DoProgress('Navigating to '+ RemoteDir);
   NavigateTo(RemoteDir);                                      { Accepts 'dir\dir' or 'dir/dir'; an absolute path starts from the server root, not from the login folder }
  end;

 { # Local dir }
 LDir := LocalDir;
 if (Length(LDir) > 0) AND (LDir[Length(LDir)] <> PathDelim)
 then LDir := LDir + PathDelim;                                { PathDelim (not literal '\') so this stays correct on POSIX }

 { # Upload }
 uploadDir(LDir);
end;



{-------------------------------------------------------------------------------------------------------------
   TFTPDetails
-------------------------------------------------------------------------------------------------------------}

procedure TFTPDetails.Clear;
begin
 Server     := '';
 RemoteDir  := '';
 User       := '';
 Parola     := '';
 OnlineAdr  := '';
 AccountName:= '';
 Passive    := FALSE;
end;


{ Wire format (must match Write): Server, RemoteDir, User, Parola, Passive, OnlineAdr, AccountName,
  then 96 reserved bytes for future fields. }
procedure TFTPDetails.Read(Stream: TLightStream);
CONST CtMaxField= 65536;                               { 64KB. ReadString defaults to a 1KB SafetyLimit; these config fields can legitimately be longer (long URLs/paths), and a too-low cap would raise mid-read and desync the whole file. 64KB still bounds a corrupted stream. }
begin
 Server     := Stream.ReadString(CtMaxField);
 RemoteDir  := Stream.ReadString(CtMaxField);
 User       := Stream.ReadString(CtMaxField);
 Parola     := Stream.ReadString(CtMaxField);          {todo 5: encrypt password}
 Passive    := Stream.ReadBoolean;
 OnlineAdr  := Stream.ReadString(CtMaxField);
 AccountName:= Stream.ReadString(CtMaxField);
 Stream.ReadPadding0(96);                              { Reserved space - lets new fields be added later without breaking old files }
end;


{ Wire format (must match Read): see TFTPDetails.Read. }
procedure TFTPDetails.Write(Stream: TLightStream);
begin
 Stream.WriteString(Server);
 Stream.WriteString(RemoteDir);
 Stream.WriteString(User);
 Stream.WriteString(Parola);                           {todo 5: encrypt password}
 Stream.WriteBoolean(Passive);
 Stream.WriteString(OnlineAdr);
 Stream.WriteString(AccountName);
 Stream.WritePadding0(96);                              { Keep in sync with Read's ReadPadding0(96) }
end;



end.
