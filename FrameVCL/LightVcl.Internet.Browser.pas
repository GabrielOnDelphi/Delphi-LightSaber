UNIT LightVcl.Internet.Browser;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Reads ONE web page with a REAL browser (WebView2) and hands back whatever a JavaScript snippet extracts from the live DOM.

   Why a real browser instead of an HTTP download:
     - It runs the site's JavaScript, so client-rendered pages (SPAs) actually have text to read.
     - It is a normal signed-in browser session, so it clears Cloudflare where an anonymous GET gets 403.
   For a plain server-rendered page a normal download is cheaper - see LightCore.Win.Download.

   HOW TO USE
     1. Drop a TEdgeBrowser on your form (do NOT create it in code - it needs a parent window).
     2. Set Browser.UserDataFolder BEFORE the first navigation. See trap 2 below.
     3. Reader:= TWebPageReader.Create(Browser);  Reader.OnPageText:= ...;  Reader.OnFailed:= ...;
     4. Reader.ReadPage(Url, TWebPageReader.BuildExtractScript('', ''));
     5. Optional: Reader.OnErrorPage:= ...;  to look at a page the server sent with an HTTP error status (a bot check). See NavigationCompleted.
     6. Optional: Reader.UserAgent:= ...;  to send another browser's name. See applyUserAgent.

   The reader is EVENT-DRIVEN. It never blocks and never pumps the message loop itself.
   Every job ends with exactly one OnPageText or one OnFailed.

   ------------------------------------------------------------------------------------------------------
   FOUR TRAPS, all verified in C:\Delphi\Delphi 13\source\internet\Vcl.Edge.pas (Delphi 13)
   ------------------------------------------------------------------------------------------------------
   1. ExecuteScript has three overloads and TWO of them busy-spin the UI thread at 100% CPU:
        ExecuteScript(JS, AFinishedProc)      -> repeat..until around PeekMessage
        ExecuteScript(JS, AJsonPath): string  -> calls the one above
        ExecuteScript(JS)                     -> asynchronous, raises OnExecuteScript
      The last one is safe, but OnExecuteScript does not say which call it answers, so the late answer of an ended job would be taken for the page of the next one.
      This unit uses none of them: sendScript calls ICoreWebView2.ExecuteScript with a TScriptHandler, which knows its job. That call is asynchronous too.

   2. UserDataFolder defaults to a folder named after the EXE:
        TPath.Combine(CLocalAppData, TPath.GetFileName(ParamStr(0) + '.WebView2'))   in TCustomEdgeBrowser.Create
      So renaming the exe silently points it at a NEW, EMPTY profile and the logged-in session is gone.
      Always set UserDataFolder explicitly.

   3. Never hide or minimize the window that hosts the browser.
      Vcl.Edge maps the VCL Visible onto WebView2 IsVisible in TCustomEdgeBrowser.CMParentVisibleChanged, and SC_MINIMIZE forces IsVisible False in TCustomEdgeBrowser.CMSysCommand.
      Chromium throttles a non-visible page (reported ~1 s task intervals, requestAnimationFrame stopped), so the SettleDelay wait can end up reading an unfinished page.
      Park the window OFF-SCREEN instead.

   4. OnNavigationCompleted never passes the HTTP status code. Its handler in TCustomEdgeBrowser.CreateCoreWebView2ControllerCompleted reads only IsSuccess and WebErrorStatus.
      So this unit does not use OnNavigationCompleted: TNavCompletedHandler registers on the WebView2 interface directly and also reads ICoreWebView2NavigationCompletedEventArgs2.HttpStatusCode.
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, System.SysUtils, System.Types, System.Classes, System.JSON,
  Vcl.ExtCtrls, Vcl.Edge, Winapi.WebView2;

CONST
  DefaultSettleDelay = 1200;   { ms between "navigation completed" and running the extractor }
  DefaultTimeout     = 30000;  { ms for the whole job }

  { Elements that are never page content. Removed from the live DOM before the text is read.
    NOTE - "form" is deliberately NOT in this list. It looks like chrome and it is not: old.reddit.com wraps
    every single comment body in <form class="usertext">, so stripping forms silently deleted every comment
    while leaving the comment headers in place. Measured 2026-07-24. A form contributes almost no innerText
    of its own anyway, so there was never much to gain. }
  DefaultStripSelectors =
    'script,style,noscript,svg,iframe,nav,header,footer,aside,'+
    '[role=''navigation''],[role=''banner''],[role=''contentinfo''],[role=''search''],[aria-hidden=''true'']';

TYPE
  TPageOutcome = (poOK, poNavFailed,
                  poEmpty,        { the script gave no text: '', null or undefined, or it raised an exception. See ScriptCompleted. }
                  poTimeout, poBrowserFailed,
                  poHttpError,    { the server answered with a status of 400 or above. Info names it: 'HTTP 404 Not Found' }
                  poChallenge,    { the OnErrorPage handler called the page on screen a challenge: at once (epWaitsForHuman), or when the guard timer ran out (epChallenge). Info names the HTTP status. }
                  poBadSelector); { the browser refused the ContentSelector given to BuildExtractScript. Info holds the browser's message. The same call fails on every page. }

  TPageTextEvent = procedure (Sender: TObject; CONST Text: string) of object;
  TPageFailEvent = procedure (Sender: TObject; Outcome: TPageOutcome; CONST Info: string) of object;

  { What the OnErrorPage handler found on an HTTP error page }
  TErrorPageVerdict = (epNoChallenge,     { wait on for a later navigation, as a reader without the handler does; the guard timer reports poHttpError }
                       epChallenge,       { a challenge that may replace itself: wait on; the guard timer reports poChallenge if it is still on screen }
                       epWaitsForHuman);  { a challenge that waits for a human click and never replaces itself: the job ends at once with poChallenge }

  { Text is the visible text of a page that the server sent with an HTTP error status (not 404 or 410), read after SettleDelay without changing the page.
    Verdict arrives as epNoChallenge. }
  TErrorPageEvent = procedure (Sender: TObject; HttpStatus: Integer; CONST Text: string; VAR Verdict: TErrorPageVerdict) of object;

  TWebPageReader = class(TObject)
   private
     FBrowser     : TCustomEdgeBrowser;
     FSettleTimer : TTimer;
     FGuardTimer  : TTimer;
     FGraceTimer  : TTimer;    { makes a 404/410 final. See NavigationCompleted. }
     FUrl         : string;
     FScript      : string;
     FBusy        : Boolean;
     FNavigated   : Boolean;   { the navigation has been issued - do not issue it twice }
     FLastNavError: string;    { remembered, not acted on. See NavigationCompleted. }
     FLastHttpStatus: Integer; { of that same failed navigation. 0 = no HTTP response arrived }
     FErrorPage   : Boolean;   { the page on screen came with an HTTP error status, so the settle timer sends ErrorPageProbe, not FScript. See NavigationCompleted. }
     FProbesSent  : Integer;   { ErrorPageProbe calls whose result has not come back yet }
     FChallengeShown: Boolean; { the OnErrorPage handler called the page on screen a challenge. A new navigation clears it. }
     FNavHooked   : Boolean;   { TNavCompletedHandler is registered - see HookNavigation }
     FNavToken    : EventRegistrationToken;
     FPendingNav  : UInt64;    { the id of the navigation that started last and has not completed yet. 0 = none. See ScriptCompleted. }
     FTicket      : Integer;   { the number of the current job. A script answer with another number belongs to a job that has ended. }
     FHandlers    : TList;     { the TScriptHandler objects still alive. Does NOT own them: COM reference counting frees them. }
     function  HookNavigation: Boolean;
     function  applyUserAgent: Boolean;
     procedure errorPageRead(CONST Text: string);
     procedure BrowserCreated     (Sender: TCustomEdgeBrowser; AResult: HResult);
     procedure NavigationStarting (Sender: TCustomEdgeBrowser; Args: TNavigationStartingEventArgs);
     procedure NavigationCompleted(NavigationId: UInt64; IsSuccess: Boolean; WebErrorStatus: COREWEBVIEW2_WEB_ERROR_STATUS; HttpStatus: Integer);
     procedure sendScript(CONST JavaScript: string);
     procedure ScriptCompleted(AResult: HResult; CONST AResultObjectAsJson: string);
     procedure SettleFire(Sender: TObject);
     procedure GuardFire (Sender: TObject);
     procedure GraceFire (Sender: TObject);
     procedure StopTimers;
     procedure Succeed(CONST Text: string);
     procedure Fail(Outcome: TPageOutcome; CONST Info: string);
   public
     SettleDelay: Integer;         { ms. Raise it for slow single-page applications. }
     TimeOut    : Integer;         { ms. Whole job. Guarantees the caller is never left hanging. }
     OnPageText : TPageTextEvent;
     OnFailed   : TPageFailEvent;
     OnErrorPage: TErrorPageEvent; { optional }
     UserAgent  : string;          { optional. The User-Agent header and navigator.userAgent of every page. '' = not changed: the browser's own, or the name an earlier job of this browser set. Set it before ReadPage. }

     constructor Create(ABrowser: TCustomEdgeBrowser);
     destructor Destroy; override;

     procedure ReadPage(CONST Url, JavaScript: string);

     { Builds the standard "give me the visible text" extractor.
       ContentSelector - CSS selector of the region to read. Empty = the whole body, and so is a selector that matches nothing. One that is not valid ends the job with poBadSelector.
       ExtraStrip      - extra CSS selectors to delete before reading (site-specific chrome). Can be empty. }
     class function BuildExtractScript(CONST ContentSelector, ExtraStrip: string): string;

     { WebView2 hands back the script result JSON-encoded: a JS string arrives wrapped in quotes and escaped. }
     class function UnwrapEnvelope(CONST Envelope: string): string;

     property Busy: Boolean read FBusy;
   end;


{ S as a JavaScript string literal, quotes included. A selector may hold double quotes (a[href="x"]) and backslashes (.a\:b). }
function JsString(CONST S: string): string;


IMPLEMENTATION

USES
  System.StrUtils;


{-------------------------------------------------------------------------------------------------------------
   NAVIGATION HANDLER - see trap 4 in the header
-------------------------------------------------------------------------------------------------------------}
TYPE
  TNavCompletedHandler = class(TInterfacedObject, ICoreWebView2NavigationCompletedEventHandler)
   private
     FReader: TWebPageReader;
   public
     constructor Create(AReader: TWebPageReader);
     function Invoke(CONST Sender: ICoreWebView2; CONST Args: ICoreWebView2NavigationCompletedEventArgs): HResult; stdcall;
   end;


constructor TNavCompletedHandler.Create(AReader: TWebPageReader);
begin
  inherited Create;
  FReader:= AReader;
end;


function TNavCompletedHandler.Invoke(CONST Sender: ICoreWebView2; CONST Args: ICoreWebView2NavigationCompletedEventArgs): HResult;
VAR
  IsSuccess     : Integer;
  WebErrorStatus: COREWEBVIEW2_WEB_ERROR_STATUS;
  HttpStatus    : Integer;
  NavigationId  : UInt64;
  Args2         : ICoreWebView2NavigationCompletedEventArgs2;
begin
  Result        := S_OK;
  IsSuccess     := 0;
  WebErrorStatus:= COREWEBVIEW2_WEB_ERROR_STATUS_UNKNOWN;
  HttpStatus    := 0;
  NavigationId  := 0;

  Args.Get_IsSuccess(IsSuccess);
  Args.Get_WebErrorStatus(WebErrorStatus);
  Args.Get_NavigationId(NavigationId);
  if Supports(Args, ICoreWebView2NavigationCompletedEventArgs2, Args2)
  then Args2.Get_HttpStatusCode(HttpStatus);

  FReader.NavigationCompleted(NavigationId, IsSuccess <> 0, WebErrorStatus, HttpStatus);
end;


{-------------------------------------------------------------------------------------------------------------
   SCRIPT HANDLER - see trap 1 in the header
-------------------------------------------------------------------------------------------------------------}
TYPE
  { WebView2 calls it later, maybe after the reader was freed: the destructor of the reader sets FReader to NIL in every handler still alive.
    An answer of a job that has ended is dropped.
    The caller's OnPageText, OnFailed and OnErrorPage run inside this call. A Delphi exception must not travel from them into WebView2's native code, so it is handed to ApplicationHandleException. }
  TScriptHandler = class(TInterfacedObject, ICoreWebView2ExecuteScriptCompletedHandler)
   private
     FReader: TWebPageReader;
     FTicket: Integer;
   public
     constructor Create(AReader: TWebPageReader; ATicket: Integer);
     destructor Destroy; override;
     function Invoke(ErrorCode: HResult; ResultJson: PWideChar): HResult; stdcall;
   end;


constructor TScriptHandler.Create(AReader: TWebPageReader; ATicket: Integer);
begin
  inherited Create;
  FReader:= AReader;
  FTicket:= ATicket;
  FReader.FHandlers.Add(Self);
end;


destructor TScriptHandler.Destroy;
begin
  if FReader <> NIL
  then FReader.FHandlers.Remove(Self);
  inherited;
end;


function TScriptHandler.Invoke(ErrorCode: HResult; ResultJson: PWideChar): HResult;
begin
  Result:= S_OK;
  if FReader = NIL then EXIT;                 { the reader was freed }
  if FTicket <> FReader.FTicket then EXIT;    { the answer of an earlier job }

  TRY
    FReader.ScriptCompleted(ErrorCode, string(ResultJson));
  EXCEPT
    if Assigned(ApplicationHandleException)
    then ApplicationHandleException(Self)
    else RAISE;
  END;
end;


{ Reason phrases from RFC 9110, section 15; 429 from RFC 6585. A status not listed is shown as a bare number. }
function HttpStatusText(Status: Integer): string;
begin
  { Microsoft: HttpStatusCode is 0 when "the navigation failed before a response was received", for example "if the hostname was not found, or if there was a network error".
    https://learn.microsoft.com/en-us/microsoft-edge/webview2/reference/win32/icorewebview2navigationcompletedeventargs2 }
  if Status = 0 then EXIT('no HTTP response');

  case Status of
    400: Result:= 'Bad Request';
    401: Result:= 'Unauthorized';
    403: Result:= 'Forbidden';
    404: Result:= 'Not Found';
    405: Result:= 'Method Not Allowed';
    408: Result:= 'Request Timeout';
    410: Result:= 'Gone';
    429: Result:= 'Too Many Requests';
    500: Result:= 'Internal Server Error';
    502: Result:= 'Bad Gateway';
    503: Result:= 'Service Unavailable';
    504: Result:= 'Gateway Timeout';
  else
    Result:= '';
  end;

  Result:= Trim('HTTP ' + IntToStr(Status) + ' ' + Result);
end;


CONST
  { Starts every result of ErrorPageProbe. ScriptCompleted gets the answers of both scripts, so the result names its own script. }
  ErrorPageTag = '[TWebPageReader.ErrorPageProbe]';

  { Start the result of BuildExtractScript when it is an error message, not page text }
  BadSelectorTag = '[TWebPageReader.BadSelector]';
  ScriptErrorTag = '[TWebPageReader.ScriptError]';

  { Reads the visible text of an HTTP error page. Unlike BuildExtractScript it deletes nothing from the page, because the job may go on waiting on this page. }
  ErrorPageProbe =
    '(function(){'+
    '  try{ return "' + ErrorPageTag + '" + ((document.body && document.body.innerText) || ""); }'+
    '  catch(e){ return "' + ErrorPageTag + '"; }'+
    '})();';


{ A TTimer with Interval 0 never fires: TTimer.UpdateTimer in Vcl.ExtCtrls.pas calls SetTimer only when FInterval <> 0. So --wait 0 would otherwise end every read in a timeout. }
procedure RestartTimer(Timer: TTimer; Interval: Integer);
begin
  Timer.Enabled := FALSE;
  if Interval < 1
  then Timer.Interval:= 1
  else Timer.Interval:= Interval;
  Timer.Enabled := TRUE;
end;



{-------------------------------------------------------------------------------------------------------------
   TWebPageReader
-------------------------------------------------------------------------------------------------------------}

constructor TWebPageReader.Create(ABrowser: TCustomEdgeBrowser);
begin
  inherited Create;
  Assert(ABrowser <> NIL, 'TWebPageReader needs a browser!');
  FBrowser := ABrowser;
  FHandlers:= TList.Create;

  SettleDelay:= DefaultSettleDelay;
  TimeOut    := DefaultTimeout;

  { We own these events for as long as we live. OnNavigationCompleted and OnExecuteScript are deliberately not used - see traps 4 and 1 in the header. }
  FBrowser.OnCreateWebViewCompleted:= BrowserCreated;
  FBrowser.OnNavigationStarting    := NavigationStarting;

  FSettleTimer:= TTimer.Create(NIL);
  FSettleTimer.Enabled := FALSE;
  FSettleTimer.OnTimer := SettleFire;

  FGuardTimer:= TTimer.Create(NIL);
  FGuardTimer.Enabled := FALSE;
  FGuardTimer.OnTimer := GuardFire;

  FGraceTimer:= TTimer.Create(NIL);
  FGraceTimer.Enabled := FALSE;
  FGraceTimer.OnTimer := GraceFire;
end;


destructor TWebPageReader.Destroy;
VAR i: Integer;
begin
  StopTimers;
  FreeAndNil(FSettleTimer);
  FreeAndNil(FGuardTimer);
  FreeAndNil(FGraceTimer);

  { See TScriptHandler. NIL when the constructor raised before it made the list. }
  if FHandlers <> NIL then
    for i:= 0 to FHandlers.Count-1 do
      TScriptHandler(FHandlers[i]).FReader:= NIL;
  FreeAndNil(FHandlers);

  if FBrowser <> NIL then
   begin
     FBrowser.OnCreateWebViewCompleted:= NIL;
     FBrowser.OnNavigationStarting    := NIL;

     { WebView2 calls its handlers on this (the UI) thread, so once the handler is removed it can never call this object again. }
     if FNavHooked AND (FBrowser.DefaultInterface <> NIL)
     then FBrowser.DefaultInterface.remove_NavigationCompleted(FNavToken);
   end;

  inherited;
end;


{ Registers TNavCompletedHandler (see trap 4 in the header). Only possible once the WebView exists: DefaultInterface is NIL before that. }
function TWebPageReader.HookNavigation: Boolean;
VAR
  Handler: ICoreWebView2NavigationCompletedEventHandler;
  HR: HResult;
begin
  if FNavHooked then EXIT(TRUE);
  Assert(FBrowser.DefaultInterface <> NIL, 'HookNavigation: the WebView does not exist yet!');

  Handler:= TNavCompletedHandler.Create(Self);   { held in a variable, never passed as a temporary, so its reference count is 1 during the call }
  HR:= FBrowser.DefaultInterface.add_NavigationCompleted(Handler, FNavToken);
  if Winapi.Windows.Failed(HR) then
    begin
      Fail(poBrowserFailed, 'Cannot register the navigation handler. HRESULT $'+ IntToHex(HR, 8));
      EXIT(FALSE);
    end;

  FNavHooked:= TRUE;
  Result:= TRUE;
end;


{ Gives the browser the name in UserAgent, through ICoreWebView2Settings2.UserAgent (Winapi.WebView2.pas line 4746). Only possible once the WebView exists.
  A browser that refuses it ends the job: no page may see the browser's own name when the caller asked for another one. }
function TWebPageReader.applyUserAgent: Boolean;
VAR
  Settings : ICoreWebView2Settings;
  Settings2: ICoreWebView2Settings2;
  HR: HResult;
begin
  if UserAgent = '' then EXIT(TRUE);
  Assert(FBrowser.DefaultInterface <> NIL, 'applyUserAgent: the WebView does not exist yet!');

  HR:= FBrowser.DefaultInterface.Get_Settings(Settings);
  if Winapi.Windows.Failed(HR) OR NOT Supports(Settings, ICoreWebView2Settings2, Settings2) then
    begin
      Fail(poBrowserFailed, 'This WebView2 cannot change its user agent (no ICoreWebView2Settings2). HRESULT $'+ IntToHex(HR, 8));
      EXIT(FALSE);
    end;

  HR:= Settings2.Set_UserAgent(PWideChar(UserAgent));
  if Winapi.Windows.Failed(HR) then
    begin
      Fail(poBrowserFailed, 'WebView2 refused the user agent. HRESULT $'+ IntToHex(HR, 8));
      EXIT(FALSE);
    end;

  Result:= TRUE;
end;


{-------------------------------------------------------------------------------------------------------------
   THE JOB
-------------------------------------------------------------------------------------------------------------}

procedure TWebPageReader.ReadPage(CONST Url, JavaScript: string);
begin
  Assert(NOT FBusy, 'TWebPageReader is already reading a page!');
  Assert(Url <> '', 'Empty URL!');

  FUrl         := Url;
  FScript      := JavaScript;
  FBusy        := TRUE;
  FNavigated   := FALSE;
  FLastNavError:= '';
  FLastHttpStatus:= 0;
  FErrorPage   := FALSE;
  FProbesSent  := 0;
  FPendingNav  := 0;
  FChallengeShown:= FALSE;
  Inc(FTicket);

  { The guard timer is armed FIRST, so even a browser that never initialises ends the job. }
  RestartTimer(FGuardTimer, TimeOut);

  { The very first navigation only kicks off the (asynchronous) creation of the WebView.
    We do not rely on Vcl.Edge replaying the URL afterwards - BrowserCreated navigates explicitly instead. }
  if FBrowser.BrowserControlState = TCustomEdgeBrowser.TBrowserControlState.Created
  then
    begin
      { The state stays "Created" while Vcl.Edge makes a new WebView after the window handle was recreated (TCustomEdgeBrowser.CreateWnd).
        The job does not wait for it: Vcl.Edge loads the OLD address right after BrowserCreated, and that page would be read as the page of this job. }
      if FBrowser.DefaultInterface = NIL then
        begin
          Fail(poBrowserFailed, 'The browser is being made again after its window was recreated. Try again in a moment.');
          EXIT;
        end;

      if NOT HookNavigation then EXIT;
      if NOT applyUserAgent then EXIT;
      FNavigated:= TRUE;
      FBrowser.Navigate(FUrl);
    end
  else
    FBrowser.CreateWebView;
end;


{ Vcl.Edge calls this from inside a WebView2 completion handler, so an exception (of the caller's OnFailed) must not leave it. See TScriptHandler. }
procedure TWebPageReader.BrowserCreated(Sender: TCustomEdgeBrowser; AResult: HResult);
begin
  { Every success announces a NEW WebView. Vcl.Edge makes one again when the window handle of the browser is recreated (TCustomEdgeBrowser.CreateWnd), or on ReinitializeWebView.
    The navigation handler and the user agent of the old one are gone with it. }
  if Winapi.Windows.Succeeded(AResult)
  then FNavHooked:= FALSE;

  if NOT FBusy then EXIT;

  TRY
    if Winapi.Windows.Failed(AResult) then
      begin
        Fail(poBrowserFailed, 'WebView2 could not be created. HRESULT $'+ IntToHex(AResult, 8)
                            + '. Is the WebView2 runtime installed, and is this exe allowed through the firewall?');
        EXIT;
      end;

    if NOT HookNavigation then EXIT;
    if NOT applyUserAgent then EXIT;

    if NOT FNavigated then
      begin
        FNavigated:= TRUE;
        FBrowser.Navigate(FUrl);
      end;
  EXCEPT
    if Assigned(ApplicationHandleException)
    then ApplicationHandleException(Self)
    else RAISE;
  END;
end;


{ WebView2 fires this several times for ONE logical page: a redirect replaces the first navigation, and the replaced one completes as FAILED with status UNKNOWN (Chromium's ERR_ABORTED).
  Measured 2026-07-24 on old.reddit.com, which reports exactly that and then loads fine.
  So a failure is normally NOT final here - it is only remembered.
  The job ends when a navigation SUCCEEDS and the page settles, or when the guard timer runs out.
  The guard then reports the last remembered failure, which is a far more useful message than "timed out".

  The one exception is HTTP 404 and 410: the server itself says the URL is wrong. That failure becomes final after SettleDelay, unless a new navigation starts first (a 404 page may redirect by script - see NavigationStarting).
  Measured 2026-09-15, before this rule: a 404 cost the whole 30 s timeout and the message did not say 404.
  Every other error status keeps the full wait. A page that clears itself - an anti-bot challenge that reloads the real page once its script has run - may be served with one of them.
  [UNVERIFIED: which status codes the anti-bot services use. Cloudflare's own page on detecting a challenge response names only the cf-mitigated header.]

  A bot check can also wait for a human click and never replace itself: booklooker.de sends such a page with HTTP 503 (measured: still there after 30 s).
  Only the caller knows such a page by its text. So, when OnErrorPage is assigned, the settle timer reads an error page (any status of 400 or above but 404 and 410) with ErrorPageProbe and hands the text to OnErrorPage, which may stop the job (errorPageRead). }
procedure TWebPageReader.NavigationCompleted(NavigationId: UInt64; IsSuccess: Boolean; WebErrorStatus: COREWEBVIEW2_WEB_ERROR_STATUS; HttpStatus: Integer);
begin
  if NavigationId = FPendingNav
  then FPendingNav:= 0;

  if NOT FBusy then EXIT;

  if NOT IsSuccess then
    begin
      FLastHttpStatus:= HttpStatus;
      FLastNavError  := 'Navigation failed: ' + HttpStatusText(HttpStatus) + '. WebErrorStatus= ' + IntToStr(Ord(WebErrorStatus));

      { The error page has replaced any earlier page, so a settle still pending from that page would read the error page as content. }
      if HttpStatus >= 400
      then FSettleTimer.Enabled:= FALSE;

      if (HttpStatus = 404) OR (HttpStatus = 410) then
        begin
          FErrorPage:= FALSE;
          RestartTimer(FGraceTimer, SettleDelay);
        end
      else
        if (HttpStatus >= 400) AND Assigned(OnErrorPage) then
          begin
            FErrorPage:= TRUE;
            RestartTimer(FSettleTimer, SettleDelay);
          end;
      EXIT;
    end;

  { This page replaced any earlier failure, so a later timeout must not report that failure. }
  FGraceTimer.Enabled:= FALSE;
  FLastNavError      := '';
  FLastHttpStatus    := 0;
  FErrorPage         := FALSE;

  { Let the page finish its deferred scripts before reading it. See the header note about window visibility.
    A later navigation (a redirect that really landed somewhere else) simply restarts the settle, so the page we read is always the LAST one that loaded. }
  RestartTimer(FSettleTimer, SettleDelay);
end;


{ A new navigation may still replace a 404 page, so the 404 is not final yet. If the new one fails too, NavigationCompleted judges it afresh.
  The same holds for any other error page: the new navigation replaces it, so it is no longer read, and a challenge on it is no longer on screen. }
procedure TWebPageReader.NavigationStarting(Sender: TCustomEdgeBrowser; Args: TNavigationStartingEventArgs);
begin
  FGraceTimer.Enabled:= FALSE;
  FChallengeShown    := FALSE;
  Args.ArgsInterface.Get_NavigationId(FPendingNav);

  if FErrorPage then
    begin
      FErrorPage:= FALSE;
      FSettleTimer.Enabled:= FALSE;
    end;
end;


procedure TWebPageReader.SettleFire(Sender: TObject);
begin
  FSettleTimer.Enabled:= FALSE;
  if NOT FBusy then EXIT;

  { Both calls are asynchronous - the result arrives in ScriptCompleted }
  if FErrorPage then
    begin
      Inc(FProbesSent);
      sendScript(ErrorPageProbe);
    end
  else
    sendScript(FScript);
end;


{ See trap 1 in the header. A script that WebView2 does not take gets no answer: the guard timer then ends the job. }
procedure TWebPageReader.sendScript(CONST JavaScript: string);
VAR Handler: ICoreWebView2ExecuteScriptCompletedHandler;
begin
  if FBrowser.DefaultInterface = NIL then EXIT;

  Handler:= TScriptHandler.Create(Self, FTicket);   { held in a variable, never passed as a temporary }
  FBrowser.DefaultInterface.ExecuteScript(PWideChar(JavaScript), Handler);
end;


{ Microsoft on ExecuteScript (https://learn.microsoft.com/en-us/microsoft-edge/webview2/reference/win32/icorewebview2):
    - a result that is undefined, and a script that throws, both give the JSON text null. That is no page text.
    - "If the method is run after the NavigationStarting event during a navigation, the script runs in the new document when loading it, around the time ContentLoading is run."
      So when a page is being replaced while the settle timer fires, the extractor runs in a document that has no text yet. The job then waits on for the completion of that navigation, which restarts the settle. }
procedure TWebPageReader.ScriptCompleted(AResult: HResult; CONST AResultObjectAsJson: string);
VAR Text: string;
begin
  if NOT FBusy then EXIT;

  if Winapi.Windows.Failed(AResult) then
    begin
      { A failed result carries no ErrorPageTag, so it cannot be matched to its script. While a probe is out, the failure is counted as the probe's and the job waits on.
        At worst a failed FScript then ends at the guard timer instead of at once. }
      if FProbesSent > 0 then
        begin
          Dec(FProbesSent);
          EXIT;
        end;

      Fail(poNavFailed, 'The extractor script failed. HRESULT $'+ IntToHex(AResult, 8));
      EXIT;
    end;

  Text:= UnwrapEnvelope(AResultObjectAsJson);

  { The text of an error page never reaches OnPageText }
  if StartsStr(ErrorPageTag, Text) then
    begin
      if FProbesSent > 0 then Dec(FProbesSent);
      errorPageRead(Copy(Text, Length(ErrorPageTag) + 1, MaxInt));
      EXIT;
    end;

  if StartsStr(BadSelectorTag, Text) then
    begin
      Fail(poBadSelector, 'The CSS selector is not valid. ' + Copy(Text, Length(BadSelectorTag) + 1, MaxInt));
      EXIT;
    end;

  if StartsStr(ScriptErrorTag, Text) then
    begin
      Fail(poNavFailed, 'The extractor script failed. ' + Copy(Text, Length(ScriptErrorTag) + 1, MaxInt));
      EXIT;
    end;

  if (Trim(Text) = '') OR (AResultObjectAsJson = 'null') then
    begin
      if FPendingNav <> 0 then EXIT;
      Fail(poEmpty, 'The page returned no text.');
    end
  else
    Succeed(Text);
end;


{ The text of an HTTP error page, read by ErrorPageProbe. See NavigationCompleted. }
procedure TWebPageReader.errorPageRead(CONST Text: string);
VAR Verdict: TErrorPageVerdict;
begin
  if NOT FErrorPage then EXIT;              { a navigation started after the probe was sent: this text belongs to a page that is gone }
  if NOT Assigned(OnErrorPage) then EXIT;
  if Trim(Text) = '' then EXIT;             { nothing to judge: wait on }

  Verdict:= epNoChallenge;
  OnErrorPage(Self, FLastHttpStatus, Text, Verdict);
  FChallengeShown:= Verdict <> epNoChallenge;

  if Verdict = epWaitsForHuman
  then Fail(poChallenge, FLastNavError);
end;


procedure TWebPageReader.GuardFire(Sender: TObject);
VAR Info: string;
begin
  if NOT FBusy then EXIT;   { a tick can still arrive after the timer was stopped (KillTimer leaves a posted WM_TIMER in the queue), and the job has had its one event already }

  if FLastNavError = '' then
    begin
      Fail(poTimeout, 'Timed out after ' + IntToStr(TimeOut) + ' ms.');
      EXIT;
    end;

  Info:= FLastNavError + ' (and no later navigation succeeded within ' + IntToStr(TimeOut) + ' ms)';
  if FChallengeShown
  then Fail(poChallenge, Info)
  else
    if FLastHttpStatus >= 400
    then Fail(poHttpError, Info)
    else Fail(poNavFailed, Info);
end;


{ A 404 or 410 that nothing replaced within SettleDelay. See NavigationCompleted. }
procedure TWebPageReader.GraceFire(Sender: TObject);
begin
  FGraceTimer.Enabled:= FALSE;
  if NOT FBusy then EXIT;

  Fail(poHttpError, FLastNavError);
end;


{-------------------------------------------------------------------------------------------------------------
   OUTCOME
-------------------------------------------------------------------------------------------------------------}

procedure TWebPageReader.StopTimers;
begin
  if FSettleTimer <> NIL then FSettleTimer.Enabled:= FALSE;
  if FGuardTimer  <> NIL then FGuardTimer .Enabled:= FALSE;
  if FGraceTimer  <> NIL then FGraceTimer .Enabled:= FALSE;
end;


procedure TWebPageReader.Succeed(CONST Text: string);
begin
  StopTimers;
  FBusy:= FALSE;
  if Assigned(OnPageText) then OnPageText(Self, Text);
end;


procedure TWebPageReader.Fail(Outcome: TPageOutcome; CONST Info: string);
VAR Reason: string;
begin
  Reason:= Info;   { a counted copy. Info can be the field FLastNavError, and a handler that calls ReadPage or frees the reader releases that string while it still reads it. }
  StopTimers;
  FBusy:= FALSE;
  if Assigned(OnFailed) then OnFailed(Self, Outcome, Reason);
end;


{-------------------------------------------------------------------------------------------------------------
   JAVASCRIPT
-------------------------------------------------------------------------------------------------------------}

function JsString(CONST S: string): string;
VAR Value: TJSONString;
begin
  Value:= TJSONString.Create(S);
  TRY
    Result:= Value.ToJSON;   { escapes quotes, backslashes, control characters and every character above 127, so U+2028 too }
  FINALLY
    FreeAndNil(Value);
  END;
end;


class function TWebPageReader.BuildExtractScript(CONST ContentSelector, ExtraStrip: string): string;
VAR
  Strip: string;
  Root : string;
  Check: string;   { tries the caller's selector alone, so that an error in the strip list is not reported as his }
begin
  Check:= '';
  Strip:= DefaultStripSelectors;
  if ExtraStrip <> '' then Strip:= Strip + ',' + ExtraStrip;

  if ContentSelector = ''
  then Root:= 'document.body'
  else
    begin
      Root := '(document.querySelector(' + JsString(ContentSelector) + ') || document.body)';
      Check:= '  try{ document.querySelector(' + JsString(ContentSelector) + '); } catch(e) { return "' + BadSelectorTag + '" + e.message; }';
    end;

  { We delete the chrome from the LIVE document instead of from a clone. Two reasons:
      - innerText on a DETACHED node gets no layout, so Chromium degrades it to textContent - the line breaks and the hidden-element filtering that make innerText worth using are both lost.
      - This reader opens one page and then the process exits, so mutating the page costs nothing. }
  Result:=
    '(function(){'+
    Check+
    '  try{'+
    '    var junk = document.querySelectorAll(' + JsString(Strip) + ');'+
    '    for (var i = junk.length-1; i >= 0; i--){ if (junk[i].parentNode) junk[i].parentNode.removeChild(junk[i]); }'+
    '    var root = ' + Root + ';'+
    '    if (!root) return "";'+
    '    return root.innerText || root.textContent || "";'+
    '  } catch(e) { return "' + ScriptErrorTag + '" + e.message; }'+
    '})();';
end;


class function TWebPageReader.UnwrapEnvelope(CONST Envelope: string): string;
VAR Value: TJSONValue;
begin
  Result:= '';
  if Trim(Envelope) = '' then EXIT;

  Value:= TJSONObject.ParseJSONValue(Envelope);
  TRY
    if Value is TJSONString
    then Result:= TJSONString(Value).Value
    else
      if Value <> NIL
      then Result:= Value.ToString    { already an object/array - hand it back as it came }
      else Result:= Envelope;         { not valid JSON at all }
  FINALLY
    FreeAndNil(Value);
  END;
end;


end.
