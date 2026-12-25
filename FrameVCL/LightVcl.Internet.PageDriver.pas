UNIT LightVcl.Internet.PageDriver;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Drives ONE web page in a TEdgeBrowser (WebView2) through a queue of steps:
   open an address, wait for an element, type text into it, click it, turn the mouse wheel, read text, run a script, give a file to a file input.
   It knows no site. The caller (a "recipe") holds the addresses and the CSS selectors of its own site.
   First user: c:\Projects\Projects AI\Social Robot\ (posts to X.com).
   Design: c:\Projects\Projects AI\Social Robot\Issues\Social Robot - design.md, section 5.

   HOW TO USE
     1. Drop a TEdgeBrowser on a form (do NOT create it in code - it needs a parent window).
        Set Browser.UserDataFolder before the first Run (trap 2 in the header of LightVcl.Internet.Browser).
     2. Driver:= TPageDriver.Create(Browser);  Driver.OnDone:= ...;  Driver.OnFailed:= ...;  Driver.OnLog:= ...;
     3. Add the steps, then start them:
          Driver.Navigate('https://example.com/');
          Driver.WaitFor('#editor');
          Driver.InsertText('#editor', 'Hello');
          Driver.Click('#send');
          Driver.Run;
     4. Exactly one OnDone or one OnFailed follows.
        OnFailed names the step that failed and why. A browser that does not start fails with the step name StepBrowserStart.
        A user-agent override (or its auto-attach) that the browser refuses fails with the step name StepUserAgent (see USER AGENT OVERRIDE).
        ResultOf(Name) returns what a RunScript or ReadText step stored - also after a failure, until Clear.
     5. Free the driver BEFORE the browser (FormPreRelease is the place). The destructor unhooks the driver from the browser.

   The driver is EVENT-DRIVEN. It never blocks and never pumps the message loop.
   Timers and WebView2 completion handlers move it from step to step, so the caller's message loop must run.
   One driver per browser: the driver takes the browser's OnCreateWebViewCompleted, and so does TWebPageReader in LightVcl.Internet.Browser.

   USER AGENT OVERRIDE (opt-in; off by default)
     UserAgentOverride holds the JSON parameters of the DevTools call Emulation.setUserAgentOverride: userAgent, and optionally acceptLanguage, platform, userAgentMetadata.
     Definition: https://raw.githubusercontent.com/ChromeDevTools/devtools-protocol/master/pdl/domains/Emulation.pdl (saved in c:\Projects\Projects AI\Social Robot\Sources\cdp-Emulation.pdl\).
     "userAgentMetadata must be set for Client Hint headers to be sent" (same file), so a caller that changes the brand list sets it.
     Run sends the call before the first step whenever UserAgentOverride differs from the parameters sent last (or the auto-attach below is not on yet), then runs the steps.
     A queue with no steps only sends the call, so a caller can apply the override before it adds its first Navigate.
     Measured in WebView2 157 (c:\Projects\Projects AI\Social Robot\Issues\Bot detection.md, section 2.4): the override of the page session holds for later navigations, also to another site, and for dedicated workers.
     It does NOT reach a service worker or a frame of another site (an iframe from another host): both keep the browser's own values, in script and in the headers of their own requests.
     So, after the first override, the driver turns on Target.setAutoAttach (autoAttach, waitForDebuggerOnStart and flatten all true) in the page session.
     The browser then pauses each related target (a worker, a service worker, a frame of another site) and sends the event Target.attachedToTarget with a DevTools session of the target's own.
     In that session the driver sends, one right after the other, Emulation.setUserAgentOverride and Network.setUserAgentOverride (both with the parameters the page got),
     Target.setAutoAttach (for the targets of that target) and Runtime.runIfWaitingForDebugger, through ICoreWebView2_11.CallDevToolsProtocolMethodForSession.
     Definitions: https://raw.githubusercontent.com/ChromeDevTools/devtools-protocol/master/pdl/domains/Target.pdl (setAutoAttach, attachedToTarget)
     and https://learn.microsoft.com/en-us/microsoft-edge/webview2/reference/win32/icorewebview2_11, both saved in c:\Projects\Projects AI\Social Robot\ToDo\T2 - Bot detection countermeasures\Sources\D7\.
     Measured in WebView2 158 with SocialRobot.exe --probe on a local test server (c:\Projects\Projects AI\Social Robot\Issues\Bot detection.md, section 8, proposal 5):
     dedicated workers, a service worker and a frame of another site were attached and resumed, also after a navigation,
     and then showed the override where they showed "Microsoft Edge WebView2" without it: the service worker in script (its own request carried no sec-ch-ua), the frame in script and in sec-ch-ua.
     Not measured: a target inside an attached target (a worker of a frame of another site), and the auto-attach off in the destructor.
     Which of the two override calls a service worker needs was not measured; both are sent.
     A target waits paused until the UI thread handles its event, because the event handler runs on the UI thread.
     A change of UserAgentOverride reaches the page and each target attached after it; a target attached before it keeps the parameters it got.
     A failed Target.setAutoAttach in the page session fails the run with StepUserAgent; a failed call in the session of a target is only logged.
     The destructor turns auto-attach off: "When turned off, automatically detaches from all currently attached targets" (Target.pdl, setAutoAttach), so no new target waits for a driver that is gone.
     An empty UserAgentOverride sends nothing; it does not undo an override sent before.

   DOCUMENT SCRIPT (opt-in; off by default)
     DocumentScript holds JavaScript that the browser runs in every new document before the document's own first script, through ICoreWebView2.AddScriptToExecuteOnDocumentCreated:
     it "runs on all top-level document and child frame page navigations", "after the global object has been created, but before the HTML document has been parsed"
     (https://learn.microsoft.com/en-us/microsoft-edge/webview2/reference/win32/icorewebview2, saved in
     c:\Projects\Projects AI\Social Robot\Issues\Bot detection - measurements\Sources E\02_learn.microsoft.com_en-us_microsoft-edge_webview2_reference_win32_icorewebview2.txt).
     Run registers it before the user-agent override and before the first step, and waits for the browser's answer. A failure fails the run with StepDocumentScript.
     It is registered once per value: a changed DocumentScript is added beside the script registered before, which stays.
     Measured in WebView2 158 with a script that deletes window.chrome.webview (c:\Projects\Projects AI\Social Robot\Issues\Bot detection - measurements\Output - T50 - probe with doc script.txt):
     the object was gone for the page's first script, in frames made by script and read in the same task (about:blank, srcdoc), in a frame of the same site, in a frame of another site,
     and in the page after a navigation. A worker and a service worker have no window.chrome, with or without the script. Not measured: a window the page opens (window.open).

   ISOLATED WORLD
     RunScript runs in the page's own script world (ICoreWebView2.ExecuteScript), so a script of the page can read every global it makes.
     RunIsolated runs the script in a second script world of the same document: it sees the same DOM, and the page's scripts do not see its globals.
     Three DevTools calls per step: Page.getFrameTree (the id of the main frame), Page.createIsolatedWorld with that frameId and a worldName
     ("Creates an isolated world for the given frame", it answers the executionContextId), and Runtime.evaluate with that contextId and returnByValue
     ("Specifies in which execution context to perform evaluation").
     Protocol text: https://raw.githubusercontent.com/ChromeDevTools/devtools-protocol/master/pdl/domains/Page.pdl and .../pdl/js_protocol.pdl, saved in
     c:\Projects\Projects AI\Social Robot\Issues\Bot detection - measurements\Sources E\ (files 01 and 04).
     A navigation ends the world with its document. So no context id is kept: every step asks for the world again, and after a navigation it gets a new, empty one.
     The result is stored as RunScript stores it: a string as it is, any other value as JSON text, undefined as "null". A script that raises fails the step.

   ATTACH FILE
     AttachFile gives one file to a file input (input type="file"), as if a user had picked it in the file dialog. No dialog opens.
     A page script cannot fill a file input; the DevTools call DOM.setFileInputFiles can. The step sends two DevTools calls:
       1. Runtime.evaluate with returnByValue false. Its expression returns the one element that matches the selector, so the answer carries result.objectId.
          The expression throws when no element or more than one matches, or when the element is not a file input. The answer then carries exceptionDetails, and the step fails with its reason.
       2. DOM.setFileInputFiles with files [the full path] and that objectId.
     Definitions: c:\Projects\Projects AI\Social Robot\Sources\cdp-js_protocol.pdl (Runtime.evaluate line 1540, returnByValue line 1558, RemoteObject.objectId line 1182, ExceptionDetails line 1377)
     and c:\Projects\Projects AI\Social Robot\Sources\cdp-DOM.pdl (setFileInputFiles lines 680-690), from https://github.com/ChromeDevTools/devtools-protocol, folder pdl.
     A missing file fails the step before any call. A relative path is expanded against the current folder when the step is added.
     The size of the input does not matter: a site often hides its file input (0x0). WaitFor demands a non-zero size, so it can never wait for such an input; use WaitUntil.
     The step does not check what the page did with the file: the caller reads it back, as after InsertText.
     Measured with SocialRobot.exe --selftest on WebView2 157 (c:\Projects\Projects AI\Social Robot\Test page\selftest.html, an input whose CSS sets width 0, height 0, opacity 0):
     DOM.setFileInputFiles needs no DOM.enable when it gets an objectId, and the page receives an input and a change event, both with isTrusted true.
     A site may make its file input only after a click on its own media button, and that click may open the Windows file dialog:
     measured on LinkedIn (c:\Projects\Projects AI\Social Robot\Probes\Out - linkedin attach - windows dialogs.txt): a script click (element.click()) on its "Media" button
     opened a visible #32770 window "Open" of msedgewebview2.exe. So such a caller sends InterceptFileChooser(TRUE) before that click and InterceptFileChooser(FALSE) when it is done.
     Page.setInterceptFileChooserDialog: "When file chooser interception is enabled, native file chooser dialog is not shown. Instead, a protocol event Page.fileChooserOpened is emitted."
     (https://chromedevtools.github.io/devtools-protocol/tot/Page/, saved in c:\Projects\Projects AI\Social Robot\Sources\cdp pages\02_chromedevtools.github.io_devtools-protocol_tot_Page.txt line 372).
     The driver does not listen for Page.fileChooserOpened; the event is not needed, because AttachFile sets the files itself.

   WAIT CLICKABLE
     Click with cmMouse sends its mouse events only after a hit test: document.elementFromPoint at the centre of the element must be the element or inside it.
     A covered element fails the Click step at once, before any mouse event. A site may lay a transparent element over the whole window
     (measured on X: its hashtag typeahead puts a position:fixed div with no attribute and no text in front of everything, c:\Projects\Projects AI\Social Robot\SocialRobot.XRecipe.pas, THE TYPEAHEAD).
     WaitClickable runs the same hit test as a wait step, without the click, so a caller can make the element reachable and check it BEFORE it commits to the click.

   TYPE TEXT
     TypeText types like InsertText with imKeyboard (focus the element, caret at its end, Input.insertText), but in parts, and waits PausesMs[i] before part i.
     A part that is exactly LF (#10) is an Enter key press; any other part that holds a CR or a LF raises EArgumentException when the step is added.
     The caller makes the parts and the pauses (Social Robot: c:\Projects\Projects AI\Social Robot\SocialRobot.Timing.pas). The step does not check the text that arrived: the caller reads it back.
     The waits run on the delay timer between two DevTools calls of the same step, so the step's TimeOut must cover their sum: TypeText adds the sum to the TimeOut it is given,
     and KeyCallMs per DevTools call (1 per part, 2 per Enter) and TimerTickMs per wait above 0, as TypeKeys does.

   TYPE KEYS (and InsertText with imKeyPress)
     TypeKeys presses one key per character, as a typist does: Input.dispatchKeyEvent keyDown, then keyUp, so the page gets keydown, keypress, beforeinput, input and keyup.
     Keys[i] is exactly LF (an Enter key press), or one character, or one surrogate pair (an emoji), or a longer text with no line break.
     A character that a key of a US keyboard types is pressed; an upper-case letter or a shifted symbol is pressed with Shift held around it.
     Any other part (an emoji, a letter with an accent, a longer text) goes in with one Input.insertText, as Puppeteer's Keyboard.type does for a character that is no key.
     The wait GapsMs[i] comes before the part, HoldsMs[i] between its key-down and its key-up. A part that goes in with Input.insertText has no hold.
     InsertText with imKeyPress presses the same keys with no waits at all.
     The key table and the fields of each event follow Puppeteer, saved in c:\Projects\Projects AI\Social Robot\ToDo\T2 - Bot detection countermeasures\Sources\:
       01_raw.githubusercontent.com_puppeteer_puppeteer_main_packages_puppeteer-core_src_common_USKeyboardLayo.txt (the US layout: Space line 343, Digit0-9 lines 437-446, KeyA-Z lines 447-472, punctuation lines 543-554, ShiftLeft line 322),
       02_raw.githubusercontent.com_puppeteer_puppeteer_main_packages_puppeteer-core_src_cdp_Input.ts.txt (CdpKeyboard: keyDown lines 70-82, Shift sets modifiers bit 8 before its own keyDown line 67, keyUp lines 160-168, Input.insertText line 172).
     Two departures from Puppeteer: * + - / are typed on the main keys (Digit8 and Equal with Shift, Minus, Slash), not on the numpad (Puppeteer lines 595-598),
     and a shifted character gets a Shift press around it, where Puppeteer's type() sends 'A' with modifiers 0.
     Each part costs DevTools calls (2 per key, 4 per shifted key, 1 per Input.insertText), and a wait above 0 runs on a TTimer, which fires only on a tick of the system timer.
     So the step's time-out is the TimeOut given + the waits + KeyCallMs per call + TimerTickMs per wait above 0.

   MOVE POINTER and PRESS POINTER (a click in two steps, as a hand makes it)
     MovePointer moves the mouse along a curved path to a point inside the element, and clicks nothing.
     The point is given in 1/1000 of the element's width and height (500,500 is the centre). The step scrolls the element to the centre, checks that it is enabled,
     and hit-tests THAT point (document.elementFromPoint must be the element or inside it), before any mouse event.
     The path starts where the last mouse event of this driver went (MovePointer or Click with cmMouse); before the first one, at the centre of the viewport.
     It is a quadratic curve whose control point lies BendPermille/1000 of the path's length beside the middle of the straight line;
     the points are spaced by smoothstep (3t^2 - 2t^3), so the pointer speeds up and slows down. The last point is the target point itself.
     WaitsMs[i] comes before point i. A point that rounds to the pixel of the point sent before it is not sent; its wait goes to the next point sent.
     PressPointer then presses the left button at the point where the last MovePointer to the SAME selector ended, holds it HoldMs, and releases it.
     It does not scroll and sends no mouse move: it hit-tests that point again (and checks that the element is enabled), and fails, pressing nothing,
     when the point is covered, when no MovePointer to that selector ended since the last Navigate, or when a Click with cmMouse moved the pointer or a Wheel scrolled the page since.
     So a caller can move the pointer before its last checks and press later, on the same point, with no jump of the pointer between.
     The fields of the three mouse events follow Puppeteer's CdpMouse (the file 02_... named in TYPE KEYS: move lines 304-323, down lines 328-349, up lines 353-374).
     The time-outs grow as in TYPE KEYS: KeyCallMs per call and TimerTickMs per wait above 0.

   WHEEL (turns of the mouse wheel, as a hand scrolls a page)
     Wheel sends one Input.dispatchMouseEvent of type mouseWheel per entry of DeltasY, WaitsMs[i] before entry i, with deltaX 0.
     DeltasY are CSS pixels ("Y delta in CSS pixels for mouse wheel event", c:\Projects\Projects AI\Social Robot\Sources\cdp-Input.pdl lines 200-203); a positive delta scrolls down.
     Every event goes to the pointer's place: where the last mouse event of this driver went (MovePointer, Click with cmMouse, Wheel), as Puppeteer's CdpMouse.wheel
     sends it at its own position (the file 02_... named in TYPE KEYS, lines 407-421, whose fields it sends too). Before the first mouse event it is the centre of the viewport,
     which then becomes the pointer's place. A place outside the viewport is moved to its nearest edge. The step sends no mouse move and clicks nothing.
     It scrolls whatever the page scrolls under that point; the caller reads the result with a script of its own.
     A wheel ends the place PressPointer may press on, because the page moved under the pointer: a press needs a new MovePointer after it.
     The time-out grows as in TYPE KEYS: KeyCallMs per call and TimerTickMs per wait above 0.

   ------------------------------------------------------------------------------------------------------
   TRAPS
   ------------------------------------------------------------------------------------------------------
   1. Two of the three TCustomEdgeBrowser.ExecuteScript overloads busy-spin the UI thread: the repeat..until around PeekMessage (c:\Delphi\Delphi 13\source\internet\Vcl.Edge.pas lines 1667-1674), and the overload at line 1677 calls that one.
      The third one is asynchronous, but every call reports through the ONE OnExecuteScript event, so two answers cannot be told apart.
      This unit calls ICoreWebView2.ExecuteScript on Browser.DefaultInterface, with a handler of its own for each call.

   2. A navigation that fails is not final.
      A redirect makes the replaced navigation complete as FAILED (measured on old.reddit.com, TWebPageReader.NavigationCompleted in LightVcl.Internet.Browser).
      A Navigate step ends at the first SUCCESSFUL completion. A failure is only remembered, and named when the step times out.
      TEdgeBrowser.OnNavigationCompleted passes no HTTP status, so TNavHandler registers on the WebView2 interface itself.

   3. WebView2 calls a completion handler later, on the UI thread - maybe after the driver was freed.
      Each handler holds a plain reference to its driver. The destructor sets that reference to NIL in every handler still alive, and a handler with NIL does nothing.
      Every request also carries a ticket number. An answer that arrives after its step ended (a time-out, Cancel) carries an old ticket and is ignored.

   4. A Delphi exception must never travel into WebView2's native code.
      Every handler catches it and hands it to ApplicationHandleException (System.Classes), which a VCL program sets to TApplication.HandleException (c:\Delphi\Delphi 13\source\vcl\Vcl.Forms.pas line 12276).

   5. imPaste sends a synthetic paste event with the text in its clipboardData. The system clipboard is never touched.
      Such an event inserts text only when the page's own paste handler reads clipboardData and inserts it, as rich editors do.
      [UNVERIFIED: that Chromium itself never inserts the text of a synthetic paste event.]
      cmMouse and imKeyboard go through the DevTools protocol (domain Input) instead, so the page receives them as real input.

   6. Every selector and text goes into JavaScript through JsString (a JSON string literal), never glued in between quotes.
      A post text holds quotes, apostrophes and line breaks.

   7. A TTimer with Interval 0 never fires: TTimer.UpdateTimer calls SetTimer only when FInterval <> 0 (c:\Delphi\Delphi 13\source\vcl\Vcl.ExtCtrls.pas line 3233).
      restartTimer uses at least 1 ms, so Pause(0) still ends.

   The DevTools commands and their parameters: https://raw.githubusercontent.com/ChromeDevTools/devtools-protocol/master/pdl/domains/Input.pdl
   (saved as c:\Projects\Projects AI\Social Robot\Sources\cdp-Input.pdl).
   The values sent for Enter, Escape, Tab and Backspace follow Puppeteer's US layout (the file named in TYPE KEYS, lines 319, 340, 303, 302).
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, System.SysUtils, System.Classes, System.Types, System.Contnrs, System.Generics.Collections,
  Vcl.ExtCtrls, Vcl.Edge, Winapi.WebView2;

CONST
  DefaultPollInterval = 250;               { ms between two checks of a wait step }
  BrowserStartTimeOut = 60000;             { ms for the WebView2 browser to start }
  StepBrowserStart    = 'browser start';   { the StepName that OnFailed passes when the WebView2 browser does not start }
  StepUserAgent       = 'user agent override';   { the StepName that OnFailed passes when Emulation.setUserAgentOverride or its Target.setAutoAttach fails }
  UserAgentTimeOut    = 10000;             { ms for the answer to Emulation.setUserAgentOverride, and again to Target.setAutoAttach and to the document script }
  StepDocumentScript  = 'document script';   { the StepName that OnFailed passes when AddScriptToExecuteOnDocumentCreated fails }

TYPE
  TClickMode  = (cmMouse,        { DevTools mouse events at the centre of the element: a real, trusted click }
                 cmScript);      { element.click() in JavaScript }
  TInsertMode = (imKeyboard,     { focus the element, then Input.insertText line by line and an Enter key press between lines }
                 imExecCommand,  { document.execCommand('insertText') line by line, insertParagraph between lines }
                 imPaste,        { a synthetic paste event that carries the text in a DataTransfer object. The system clipboard is never touched. }
                 imKeyPress);    { focus the element, then one key press per character; Input.insertText for a character that no key types. See TYPE KEYS in the header. }

CONST
  ClickModeNames : array[TClickMode]  of string = ('cmMouse', 'cmScript');
  InsertModeNames: array[TInsertMode] of string = ('imKeyboard', 'imExecCommand', 'imPaste', 'imKeyPress');
  KeyCallMs   = 20;   { TypeText, TypeKeys, MovePointer, PressPointer, Wheel: ms of time-out per DevTools call. See TYPE KEYS in the header. }
  TimerTickMs = 16;   { TypeText, TypeKeys, MovePointer, PressPointer, Wheel: ms of time-out per wait above 0, for the timer tick it may wait in addition }

TYPE
  TPageDriver = class;
  TDriverDoneEvent = procedure(Sender: TPageDriver) of object;
  TDriverFailEvent = procedure(Sender: TPageDriver; CONST StepName, Info: string) of object;
  TDriverLogEvent  = procedure(Sender: TPageDriver; CONST Line: string) of object;

  TPageDriver = class(TObject)
  private type
    TStepKind    = (skNavigate, skWaitFor, skWaitGone, skWaitUntil, skWaitClickable, skRunScript, skReadText, skInsertText, skTypeText, skTypeKeys, skClick, skMovePointer, skPressPointer,
                    skWheel, skPressKey, skPause, skFocus, skAttachFile, skDevTools, skRunIsolated);
    TDelayAction = (daNone, daNextStep, daPoll, daPauseEnd, daNextCall);

    TDriverStep = class
      Kind      : TStepKind;
      Name      : string;        { used in the log, in OnFailed and as the key of a stored result }
      Target    : string;        { the address, the selector, the JavaScript or the key name }
      Text      : string;        { InsertText: the text. AttachFile: the full path of the file. }
      InsertMode: TInsertMode;
      ClickMode : TClickMode;
      TimeOut   : Integer;       { ms. For a Pause: its length }
      Texts     : TStringDynArray;    { TypeText, TypeKeys: the parts, each typed after its pause }
      Pauses    : TIntegerDynArray;   { TypeText, TypeKeys: ms before Texts[i]. MovePointer: ms before point i. Wheel: ms before Deltas[i]. }
      Holds     : TIntegerDynArray;   { TypeKeys: ms between the key-down and the key-up of Texts[i] }
      Deltas    : TIntegerDynArray;   { Wheel: the deltaY of each mouseWheel event, in CSS pixels }
      PointX    : Integer;       { MovePointer: the target point, in 1/1000 of the element's width... }
      PointY    : Integer;       { ...and height }
      Bend      : Integer;       { MovePointer: the control point's distance from the straight line, in 1/1000 of its length; the sign picks the side }
      HoldMs    : Integer;       { PressPointer: ms between the press and the release }
    end;
  private
    FBrowser    : TCustomEdgeBrowser;
    FSteps      : TObjectList;   { of TDriverStep. Owns them. }
    FResults    : TDictionary<string, string>;
    FHandlers   : TObjectList;   { the WebView2 handlers still alive. Does NOT own them: COM reference counting frees them. See trap 3. }
    FStepTimer  : TTimer;        { the time-out of the current step, or of the browser start }
    FDelayTimer : TTimer;        { the pause between two polls, a Pause step, and the hop to the next step }
    FDelayAction: TDelayAction;
    FBusy       : Boolean;
    FStarting   : Boolean;       { Run waits for the WebView to be created }
    FWaitingNav : Boolean;       { a Navigate step waits for its successful completion }
    FIndex      : Integer;       { the current step in FSteps }
    FTicket     : Integer;       { the ticket of the answer the driver waits for. See trap 3. }
    FPhase      : Integer;       { 0 = the first request of a step. 1 = its DevTools calls or its second script. AttachFile: 0 = Runtime.evaluate, 1 = DOM.setFileInputFiles }
    FStepStart  : UInt64;        { GetTickCount64 at the start of the current step }
    FLastSeen   : string;        { the last poll answer or navigation failure. Named when the step times out. }
    FCallMethods: TStringList;   { the DevTools calls still to send in this step... }
    FCallParams : TStringList;   { ...and their parameters, as JSON }
    FCallWaits  : TList<Integer>;   { ...and the ms to wait before each one is sent (TypeText) }
    FLastCall   : string;        { the DevTools call in flight, for the error message }
    FNavHooked  : Boolean;
    FNavToken   : EventRegistrationToken;
    FUaSending  : Boolean;       { Emulation.setUserAgentOverride is in flight; no step runs yet }
    FUaSent     : string;        { the parameters of the last override the browser accepted }
    FUaCall     : string;        { the call in flight while FUaSending: Emulation.setUserAgentOverride, Target.setAutoAttach or DocScriptCall }
    FDocSent    : string;        { the DocumentScript the browser registered last. See DOCUMENT SCRIPT in the header. }
    FAttachOn   : Boolean;       { Target.setAutoAttach is on in the page session. See USER AGENT OVERRIDE in the header. }
    FAttachRecv : ICoreWebView2DevToolsProtocolEventReceiver;   { the receiver of Target.attachedToTarget; NIL until the handler is registered }
    FAttachToken: EventRegistrationToken;
    FRemade     : Boolean;       { Vcl.Edge made the WebView again while the queue ran, so what Run sent before the first step is gone. See startNavigate. }
    FPointerX   : Integer;       { the viewport point (CSS pixels) of the last mouse event sent; -1 = none sent yet. See MOVE POINTER and WHEEL in the header. }
    FPointerY   : Integer;
    FPathX      : Integer;       { the end of the path the current MovePointer sends }
    FPathY      : Integer;
    FPressSel   : string;        { the selector of the last MovePointer that ended; '' = none, or the pointer left its end since }
    FPressX     : Integer;       { the point where that path ended: PressPointer presses there }
    FPressY     : Integer;

    function  addStep(Kind: TStepKind; CONST Name, Target: string; TimeOut: Integer): TDriverStep;
    function  current: TDriverStep;
    function  stepLabel: string;
    function  elapsedMs: string;
    procedure doLog(CONST Line: string);

    procedure browserCreated(Sender: TCustomEdgeBrowser; AResult: HResult);
    function  hookNavigation: Boolean;
    procedure navigationCompleted(IsSuccess: Boolean; WebErrorStatus: COREWEBVIEW2_WEB_ERROR_STATUS; HttpStatus: Integer);
    procedure answerArrived(Ticket: Integer; ErrorCode: HResult; CONST Json: string);

    procedure startQueue;
    procedure sendDocumentScript;
    procedure sendUserAgent;
    procedure userAgentAnswered(ErrorCode: HResult; CONST Json: string);
    procedure failUserAgent(CONST Info: string);
    procedure sendAutoAttach;
    procedure targetAttached(CONST Json: string);
    procedure sendToSession(CONST WebView11: ICoreWebView2_11; CONST SessionId, What, Method, Params: string);
    procedure sessionAnswered(CONST Method, What: string; ErrorCode: HResult; CONST Json: string);

    procedure delay(Ms: Integer; Action: TDelayAction);
    procedure delayFire(Sender: TObject);
    procedure stepTimeOut(Sender: TObject);

    procedure nextStep;
    procedure startStep;
    procedure startNavigate;
    procedure sendPoll;
    procedure sendScript(CONST JavaScript: string);
    procedure addCall(CONST Method, Params: string; WaitMs: Integer= 0);
    procedure queueKey(CONST Key: string; WaitMs: Integer= 0);
    procedure sendNextCall;
    procedure sendIsolatedCall(CONST Method, Params: string);
    procedure isolatedAnswered(CONST Json: string);
    procedure insertFocused(CONST Json: string);
    procedure typeFocused(CONST Json: string);
    procedure typeKeysFocused(CONST Json: string);
    procedure queueKeyPart(CONST Part: string; GapMs, HoldMs: Integer);
    procedure insertAnswered(CONST Json: string);
    procedure clickLocated(CONST Json: string);
    procedure pointerLocated(CONST Json: string);
    procedure pathEnded;
    procedure startPress;
    procedure pressLocated(CONST Json: string);
    procedure wheelLocated(CONST Json: string);
    procedure startAttach;
    procedure attachLocated(CONST Json: string);

    procedure finishStep;
    procedure failStep(CONST Info: string);
    procedure failRun(CONST StepName, Info: string);
    procedure succeedRun;
    procedure stopAll;
  public
    PollInterval: Integer;       { ms between two checks of a wait step. Default 250. }
    OnDone      : TDriverDoneEvent;
    OnFailed    : TDriverFailEvent;
    OnLog       : TDriverLogEvent;
    UserAgentOverride: string;   { the JSON parameters of Emulation.setUserAgentOverride. '' (the default) = the browser's own user agent. See USER AGENT OVERRIDE in the header. }
    DocumentScript   : string;   { JavaScript that runs in every new document before the document's own first script. '' (the default) = none. See DOCUMENT SCRIPT in the header. }

    constructor Create(ABrowser: TCustomEdgeBrowser);
    destructor Destroy; override;

    { Building the queue. Each call adds one step. Name is used in the log, in OnFailed, and as the key of a stored result. }
    procedure Clear;   { removes the steps and the stored results }
    procedure Navigate  (CONST Url: string; TimeOut: Integer= 30000);
    procedure WaitFor   (CONST Selector: string; TimeOut: Integer= 15000);                { an element exists AND has a non-zero size }
    procedure WaitGone  (CONST Selector: string; TimeOut: Integer= 15000);                { no visible element matches any more }
    procedure WaitUntil (CONST Name, JsCondition: string; TimeOut: Integer= 15000);       { a JavaScript expression that becomes true }
    procedure WaitClickable(CONST Selector: string; TimeOut: Integer= 5000);             { the element exists, is enabled, and nothing covers its centre: a Click with cmMouse would land on it. Clicks nothing. On a time-out the reason names what covers it. }
    procedure RunScript (CONST Name, JavaScript: string; TimeOut: Integer= 10000);        { stores the unwrapped result under Name }
    procedure RunIsolated(CONST Name, JavaScript: string; TimeOut: Integer= 10000);       { as RunScript, but in a script world of its own: the page's scripts cannot read its globals. See ISOLATED WORLD in the header. }
    procedure ReadText  (CONST Name, Selector: string; TimeOut: Integer= 10000);          { innerText of the first match, stored under Name; fails if none }
    procedure InsertText(CONST Selector, Text: string; Mode: TInsertMode= imKeyboard; TimeOut: Integer= 15000);
    procedure TypeText  (CONST Selector: string; CONST Texts: TStringDynArray; CONST PausesMs: TIntegerDynArray; TimeOut: Integer= 15000);   { imKeyboard in parts, with a pause before each part. See TYPE TEXT in the header. }
    procedure TypeKeys  (CONST Selector: string; CONST Keys: TStringDynArray; CONST GapsMs, HoldsMs: TIntegerDynArray; TimeOut: Integer= 15000);   { one key press per part, with a gap before it and a hold inside it. See TYPE KEYS in the header. }
    procedure Click     (CONST Selector: string; Mode: TClickMode= cmMouse; TimeOut: Integer= 10000);
    procedure MovePointer (CONST Selector: string; XPermille, YPermille, BendPermille: Integer; CONST WaitsMs: TIntegerDynArray; TimeOut: Integer= 10000);   { a mouse path to a point inside the element, no click. See MOVE POINTER in the header. }
    procedure PressPointer(CONST Selector: string; HoldMs: Integer; TimeOut: Integer= 10000);   { press, hold, release where the last MovePointer to Selector ended. See MOVE POINTER in the header. }
    procedure Wheel       (CONST DeltasY, WaitsMs: TIntegerDynArray; TimeOut: Integer= 10000);   { mouse wheel turns at the pointer's place, no move, no click. See WHEEL in the header. }
    procedure Focus     (CONST Selector: string; TimeOut: Integer= 10000);                { focuses the first match and puts the caret at its end; fails if none }
    procedure PressKey  (CONST Key: string);    { 'Enter', 'Escape', 'Tab', 'Backspace', 'SelectAll' (Ctrl+A) - sent to the focused element through Input.dispatchKeyEvent. Another key raises EArgumentException. }
    procedure AttachFile(CONST Selector, FilePath: string; TimeOut: Integer= 10000);  { gives the file to the ONE file input that matches Selector, hidden or not; fails if none or more than one match, or if the file does not exist. See ATTACH FILE in the header. }
    procedure InterceptFileChooser(Enabled: Boolean);   { Page.setInterceptFileChooserDialog. While on, a page that opens its file chooser gets no Windows file dialog. See ATTACH FILE in the header. }
    procedure Pause     (Ms: Integer);

    procedure Run;      { starts the queue. Ends in exactly one OnDone or one OnFailed. }
    procedure Cancel;   { stops the queue; no event fires after it }

    function  ResultOf(CONST Name: string): string;   { '' when no step stored that name }
    function  Busy: Boolean;
    class function JsString(CONST S: string): string;  { S as a JSON string literal, safe to put inside JavaScript }
  end;


IMPLEMENTATION

USES
  System.StrUtils, System.JSON, Winapi.ActiveX,
  LightCore, LightVcl.Internet.Browser;

CONST
  BrowserHint = 'Is the WebView2 runtime installed, and is WebView2Loader.dll x64 beside the exe?';
  PressKeyTimeOut = 5000;
  AutoAttachMethod = 'Target.setAutoAttach';   { see USER AGENT OVERRIDE in the header }
  DocScriptCall    = 'AddScriptToExecuteOnDocumentCreated';   { see DOCUMENT SCRIPT in the header }
  IsolatedWorldName = 'util';   { see ISOLATED WORLD in the header. Only DevTools sees the name; it names no program. }
  AutoAttachOn     = '{"autoAttach":true,"waitForDebuggerOnStart":true,"flatten":true}';
  AutoAttachOff    = '{"autoAttach":false,"waitForDebuggerOnStart":false}';


{-------------------------------------------------------------------------------------------------------------
   WEBVIEW2 HANDLERS - see traps 3 and 4 in the header
-------------------------------------------------------------------------------------------------------------}
TYPE
  TDriverHandler = class(TInterfacedObject)
  private
    FDriver: TPageDriver;
    FTicket: Integer;
  public
    constructor Create(ADriver: TPageDriver; ATicket: Integer);
    destructor Destroy; override;
  end;

  { One class answers a script, a DevTools call and the registration of a document script: the three Invoke methods have the same signature
    (c:\Delphi\Delphi 13\source\rtl\win\Winapi.WebView2.pas, ICoreWebView2ExecuteScriptCompletedHandler, ICoreWebView2CallDevToolsProtocolMethodCompletedHandler,
    ICoreWebView2AddScriptToExecuteOnDocumentCreatedCompletedHandler). For the document script the text is the id of the script. }
  TAnswerHandler = class(TDriverHandler, ICoreWebView2ExecuteScriptCompletedHandler, ICoreWebView2CallDevToolsProtocolMethodCompletedHandler,
                         ICoreWebView2AddScriptToExecuteOnDocumentCreatedCompletedHandler)
  public
    function Invoke(ErrorCode: HResult; ResultJson: PWideChar): HResult; stdcall;
  end;

  TNavHandler = class(TDriverHandler, ICoreWebView2NavigationCompletedEventHandler)
  public
    function Invoke(CONST Sender: ICoreWebView2; CONST Args: ICoreWebView2NavigationCompletedEventArgs): HResult; stdcall;
  end;

  { The event Target.attachedToTarget. See USER AGENT OVERRIDE in the header. }
  TAttachHandler = class(TDriverHandler, ICoreWebView2DevToolsProtocolEventReceivedEventHandler)
  public
    function Invoke(CONST Sender: ICoreWebView2; CONST Args: ICoreWebView2DevToolsProtocolEventReceivedEventArgs): HResult; stdcall;
  end;

  { The answer to a DevTools call in the session of an attached target. It belongs to no step, so it has no ticket. }
  TSessionHandler = class(TDriverHandler, ICoreWebView2CallDevToolsProtocolMethodCompletedHandler)
  private
    FMethod: string;
    FWhat  : string;   { the type and the address of the target }
  public
    constructor Create(ADriver: TPageDriver; CONST AMethod, AWhat: string);
    function Invoke(ErrorCode: HResult; ResultJson: PWideChar): HResult; stdcall;
  end;


constructor TDriverHandler.Create(ADriver: TPageDriver; ATicket: Integer);
begin
  inherited Create;
  FDriver:= ADriver;
  FTicket:= ATicket;
  FDriver.FHandlers.Add(Self);
end;


destructor TDriverHandler.Destroy;
begin
  if FDriver <> NIL
  then FDriver.FHandlers.Remove(Self);
  inherited;
end;


function TAnswerHandler.Invoke(ErrorCode: HResult; ResultJson: PWideChar): HResult;
begin
  Result:= S_OK;
  if FDriver = NIL then EXIT;   { the driver was freed }

  TRY
    FDriver.answerArrived(FTicket, ErrorCode, string(ResultJson));
  EXCEPT
    if Assigned(ApplicationHandleException)
    then ApplicationHandleException(Self)
    else RAISE;
  END;
end;


function TNavHandler.Invoke(CONST Sender: ICoreWebView2; CONST Args: ICoreWebView2NavigationCompletedEventArgs): HResult;
VAR
  IsSuccess     : Integer;
  WebErrorStatus: COREWEBVIEW2_WEB_ERROR_STATUS;
  HttpStatus    : Integer;
  Args2         : ICoreWebView2NavigationCompletedEventArgs2;
begin
  Result:= S_OK;
  if FDriver = NIL then EXIT;

  TRY
    IsSuccess     := 0;
    WebErrorStatus:= COREWEBVIEW2_WEB_ERROR_STATUS_UNKNOWN;
    HttpStatus    := 0;

    Args.Get_IsSuccess(IsSuccess);
    Args.Get_WebErrorStatus(WebErrorStatus);
    if Supports(Args, ICoreWebView2NavigationCompletedEventArgs2, Args2)
    then Args2.Get_HttpStatusCode(HttpStatus);

    FDriver.navigationCompleted(IsSuccess <> 0, WebErrorStatus, HttpStatus);
  EXCEPT
    if Assigned(ApplicationHandleException)
    then ApplicationHandleException(Self)
    else RAISE;
  END;
end;


{ The JSON belongs to the caller, who frees it with CoTaskMemFree, as TCustomEdgeBrowser.SubscribeToCDPEvent does (c:\Delphi\Delphi 13\source\internet\Vcl.Edge.pas lines 2198-2201). }
function TAttachHandler.Invoke(CONST Sender: ICoreWebView2; CONST Args: ICoreWebView2DevToolsProtocolEventReceivedEventArgs): HResult;
VAR
  JsonPtr: PWideChar;
  Json: string;
begin
  Result:= S_OK;
  if FDriver = NIL then EXIT;

  TRY
    JsonPtr:= NIL;
    if Winapi.Windows.Succeeded(Args.Get_ParameterObjectAsJson(JsonPtr)) then
      begin
        Json:= JsonPtr;
        CoTaskMemFree(JsonPtr);
      end;
    FDriver.targetAttached(Json);
  EXCEPT
    if Assigned(ApplicationHandleException)
    then ApplicationHandleException(Self)
    else RAISE;
  END;
end;


constructor TSessionHandler.Create(ADriver: TPageDriver; CONST AMethod, AWhat: string);
begin
  inherited Create(ADriver, 0);
  FMethod:= AMethod;
  FWhat  := AWhat;
end;


function TSessionHandler.Invoke(ErrorCode: HResult; ResultJson: PWideChar): HResult;
begin
  Result:= S_OK;
  if FDriver = NIL then EXIT;

  TRY
    FDriver.sessionAnswered(FMethod, FWhat, ErrorCode, string(ResultJson));
  EXCEPT
    if Assigned(ApplicationHandleException)
    then ApplicationHandleException(Self)
    else RAISE;
  END;
end;



{-------------------------------------------------------------------------------------------------------------
   HELPERS
-------------------------------------------------------------------------------------------------------------}

{ See trap 7 in the header. }
procedure restartTimer(Timer: TTimer; Interval: Integer);
begin
  Timer.Enabled:= FALSE;
  if Interval < 1
  then Timer.Interval:= 1
  else Timer.Interval:= Interval;
  Timer.Enabled:= TRUE;
end;


{ Every internal script returns an object: ok, fatal (waiting longer cannot help), info, and for a mouse click x and y.
  An answer that is no object - the page navigated away while the script ran, or the script did not parse - gives Ok FALSE and names the raw answer. }
procedure readAnswer(CONST Json: string; OUT Ok, Fatal: Boolean; OUT Info: string; OUT X, Y: Integer);
VAR
  Value, Field: TJSONValue;
begin
  Ok   := FALSE;
  Fatal:= FALSE;
  Info := '';
  X    := 0;
  Y    := 0;

  Value:= TJSONObject.ParseJSONValue(Json);
  TRY
    if NOT (Value is TJSONObject) then
      begin
        Info:= 'the script returned ' + Copy(Json, 1, 200);
        EXIT;
      end;

    Field:= TJSONObject(Value).GetValue('ok');
    Ok:= (Field is TJSONBool) AND TJSONBool(Field).AsBoolean;

    Field:= TJSONObject(Value).GetValue('fatal');
    Fatal:= (Field is TJSONBool) AND TJSONBool(Field).AsBoolean;

    Field:= TJSONObject(Value).GetValue('info');
    if Field <> NIL then Info:= Field.Value;

    Field:= TJSONObject(Value).GetValue('x');
    if Field is TJSONNumber then X:= TJSONNumber(Field).AsInt;

    Field:= TJSONObject(Value).GetValue('y');
    if Field is TJSONNumber then Y:= TJSONNumber(Field).AsInt;
  FINALLY
    FreeAndNil(Value);
  END;
end;


{ Wraps the body of an internal script in a function that never throws: an exception comes back as a fatal answer. }
function wrapScript(CONST Body: string): string;
begin
  Result:= '(function(){try{' + Body + '}catch(e){return {ok:false,fatal:true,info:"script error: "+e.message};}})()';
end;


{ The first line of every script that works on one element. }
function findElement(CONST Selector: string): string;
VAR Sel: string;
begin
  Sel:= TPageDriver.JsString(Selector);
  Result:= 'var e=document.querySelector(' + Sel + ');'+
           'if(!e) return {ok:false,info:"not found: "+' + Sel + '};';
end;


CONST
  { The element is disabled when its disabled property or its aria-disabled attribute says so. }
  DisabledCheck = 'if(e.disabled===true||e.getAttribute("aria-disabled")==="true") return {ok:false,info:"disabled"};';

  { "instant" because a page with CSS scroll-behavior:smooth would otherwise still be scrolling when the script reads the position. }
  ScrollToCentre = 'e.scrollIntoView({block:"center",inline:"center",behavior:"instant"});';


function waitForScript(CONST Selector: string): string;
begin
  Result:= wrapScript(
    'var e=document.querySelector(' + TPageDriver.JsString(Selector) + ');'+
    'if(!e) return {ok:false,info:"not found"};'+
    'var r=e.getBoundingClientRect();'+
    'if(r.width>0&&r.height>0) return {ok:true,info:"found"};'+
    'return {ok:false,info:"found, but its size is "+Math.round(r.width)+"x"+Math.round(r.height)};');
end;


function waitGoneScript(CONST Selector: string): string;
begin
  Result:= wrapScript(
    'var l=document.querySelectorAll(' + TPageDriver.JsString(Selector) + '),n=0;'+
    'for(var i=0;i<l.length;i++){var r=l[i].getBoundingClientRect(); if(r.width>0&&r.height>0) n++;}'+
    'return {ok:n===0,info:n+" visible"};');
end;


{ An exception in the condition is not fatal: the element it reads may simply not exist yet.
  The condition is put on lines of its own, so a // comment at its end cannot swallow the closing bracket. }
function waitUntilScript(CONST JsCondition: string): string;
begin
  Result:= '(function(){try{var v=(' + #10 + JsCondition + #10 + ');'+
           'return {ok:!!v,info:"value: "+String(v).substring(0,100)};'+
           '}catch(e){return {ok:false,info:"exception: "+e.message};}})()';
end;


function readTextScript(CONST Selector: string): string;
begin
  Result:= wrapScript(findElement(Selector) +
    'return {ok:true,info:e.innerText};');
end;


{ Focuses the element and puts the caret at its end. The answer says whether the focus landed, for the log. }
function focusScript(CONST Selector: string): string;
begin
  Result:= wrapScript(findElement(Selector) + ScrollToCentre +
    'e.focus();'+
    'if(e.tagName==="INPUT"||e.tagName==="TEXTAREA"){var n=e.value.length;try{e.setSelectionRange(n,n);}catch(x){}}'+
    'else{var s=window.getSelection(),r=document.createRange();r.selectNodeContents(e);r.collapse(false);s.removeAllRanges();s.addRange(r);}'+
    'var a=document.activeElement;'+
    'return {ok:true,info:"focused: "+(a===e||e.contains(a))+", document.hasFocus: "+document.hasFocus()};');
end;


function execCommandScript(CONST Lines: TStringDynArray): string;
VAR
  i: Integer;
  JsLines: string;
begin
  JsLines:= '[';
  for i:= 0 to High(Lines) do
    begin
      if i > 0 then JsLines:= JsLines + ',';
      JsLines:= JsLines + TPageDriver.JsString(Lines[i]);
    end;
  JsLines:= JsLines + ']';

  Result:= wrapScript(
    'var l=' + JsLines + ',ok=true;'+
    'for(var i=0;i<l.length;i++){'+
    '  if(i>0&&!document.execCommand("insertParagraph",false,null)) ok=false;'+
    '  if(l[i]!==""&&!document.execCommand("insertText",false,l[i])) ok=false;'+
    '}'+
    'return ok?{ok:true,info:""}:{ok:false,info:"document.execCommand returned false"};');
end;


function pasteScript(CONST Text: string): string;
begin
  Result:= wrapScript(
    'var t=document.activeElement;'+
    'if(!t||t===document.body) return {ok:false,info:"no element has the focus"};'+
    'var d=new DataTransfer();'+
    'd.setData("text/plain",' + TPageDriver.JsString(Text) + ');'+
    'var v=new ClipboardEvent("paste",{clipboardData:d,bubbles:true,cancelable:true});'+
    't.dispatchEvent(v);'+
    'return {ok:true,info:"paste event sent to "+t.tagName.toLowerCase()+", defaultPrevented: "+v.defaultPrevented};');
end;


CONST
  { The hit test of cmMouse and WaitClickable: x and y are the centre of e in CSS pixels, rounded, so Delphi never formats a float (a decimal comma would break the JSON).
    When elementFromPoint there is not e or inside e, the answer names what covers it (tag, id, role, data-testid, size, CSS position, text):
    that is how a popup or a transparent click catcher in front of a button shows up in the log. }
  CentrePoint =
    'var r=e.getBoundingClientRect(),x=Math.round(r.left+r.width/2),y=Math.round(r.top+r.height/2);';

  { The hit test of the point x,y; MovePointer and PressPointer set x and y themselves }
  HitAt =
    'var h=document.elementFromPoint(x,y);'+
    'if(!h||!(h===e||e.contains(h))){'+
    '  var d="nothing";'+
    '  if(h){var q=h.getBoundingClientRect();'+
    '    d=h.tagName.toLowerCase()+(h.id?" id="+h.id:"")+(h.getAttribute("role")?" role="+h.getAttribute("role"):"")+" data-testid="+(h.getAttribute("data-testid")||"")+'+
    '      " "+Math.round(q.width)+"x"+Math.round(q.height)+" "+getComputedStyle(h).position+" text="+(h.innerText||"").replace(/\s+/g," ").substring(0,60);}'+
    '  return {ok:false,info:"covered by "+d};'+
    '}';

  HitTest = CentrePoint + HitAt;


{ cmMouse: the centre of the element, after the hit test. A covered element fails the step before any mouse event is sent. }
function locateScript(CONST Selector: string): string;
begin
  Result:= wrapScript(findElement(Selector) + ScrollToCentre + DisabledCheck + HitTest +
    'return {ok:true,x:x,y:y,info:"mouse click at "+x+","+y};');
end;


{ WaitClickable: the same checks as cmMouse makes before its click, and no click. None of its answers is fatal, so the step polls until they pass or it times out. }
function clickableScript(CONST Selector: string): string;
begin
  Result:= wrapScript(findElement(Selector) + ScrollToCentre + DisabledCheck + HitTest +
    'return {ok:true,info:"reachable at "+x+","+y};');
end;


{ MovePointer: the point at XPermille, YPermille of the element, hit-tested; w and h are the viewport, for a path that starts before any mouse event }
function pointerScript(CONST Selector: string; XPermille, YPermille: Integer): string;
begin
  Result:= wrapScript(findElement(Selector) + ScrollToCentre + DisabledCheck +
    'var r=e.getBoundingClientRect(),x=Math.round(r.left+r.width*' + IntToStr(XPermille) + '/1000),y=Math.round(r.top+r.height*' + IntToStr(YPermille) + '/1000);' + HitAt +
    'return {ok:true,x:x,y:y,w:window.innerWidth,h:window.innerHeight,info:"pointer target "+x+","+y+" in "+Math.round(r.width)+"x"+Math.round(r.height)+" at "+Math.round(r.left)+","+Math.round(r.top)};');
end;


{ PressPointer: the same point again, with no scroll }
function pressScript(CONST Selector: string; X, Y: Integer): string;
begin
  Result:= wrapScript(findElement(Selector) + DisabledCheck +
    'var x=' + IntToStr(X) + ',y=' + IntToStr(Y) + ';' + HitAt +
    'return {ok:true,x:x,y:y,info:"press at "+x+","+y};');
end;


{ Wheel: the size of the viewport, for the pointer's place before any mouse event and for the clamp }
function viewportScript: string;
begin
  Result:= wrapScript('return {ok:true,w:window.innerWidth,h:window.innerHeight,info:"viewport "+window.innerWidth+"x"+window.innerHeight};');
end;


function scriptClickScript(CONST Selector: string): string;
begin
  Result:= wrapScript(findElement(Selector) + ScrollToCentre + DisabledCheck +
    'e.click();'+
    'return {ok:true,info:"clicked"};');
end;


{ The two DevTools key events of one key press. FALSE for a key this unit does not know.
  A key that types text is sent as keyDown with that text; a key that types nothing as rawKeyDown: the definition of "text" says it is "Not needed for keyUp and rawKeyDown events" (Input.pdl lines 110-111). }
function keyEvents(CONST Key: string; OUT Down, Up: string): Boolean;
begin
  Result:= TRUE;
  if SameText(Key, 'Enter') then
    begin
      Down:= '{"type":"keyDown","key":"Enter","code":"Enter","windowsVirtualKeyCode":13,"text":"\r","unmodifiedText":"\r"}';
      Up  := '{"type":"keyUp","key":"Enter","code":"Enter","windowsVirtualKeyCode":13}';
    end
  else
    if SameText(Key, 'Escape') then
      begin
        Down:= '{"type":"rawKeyDown","key":"Escape","code":"Escape","windowsVirtualKeyCode":27}';
        Up  := '{"type":"keyUp","key":"Escape","code":"Escape","windowsVirtualKeyCode":27}';
      end
    else
      if SameText(Key, 'Tab') then
        begin
          Down:= '{"type":"rawKeyDown","key":"Tab","code":"Tab","windowsVirtualKeyCode":9}';
          Up  := '{"type":"keyUp","key":"Tab","code":"Tab","windowsVirtualKeyCode":9}';
        end
      else
        if SameText(Key, 'Backspace') then
          begin
            { VK_BACK = 8 (c:\Delphi\Delphi 13\source\rtl\win\Winapi.Windows.pas) }
            Down:= '{"type":"rawKeyDown","key":"Backspace","code":"Backspace","windowsVirtualKeyCode":8}';
            Up  := '{"type":"keyUp","key":"Backspace","code":"Backspace","windowsVirtualKeyCode":8}';
          end
        else
          if SameText(Key, 'SelectAll') then
            begin
              { Ctrl+A. "modifiers" 2 is Ctrl, and "commands" carries the editing command (Input.pdl, parameters of dispatchKeyEvent). VK_A = $41 = 65 (Winapi.Windows.pas). }
              Down:= '{"type":"rawKeyDown","key":"a","code":"KeyA","windowsVirtualKeyCode":65,"modifiers":2,"commands":["selectAll"]}';
              Up  := '{"type":"keyUp","key":"a","code":"KeyA","windowsVirtualKeyCode":65,"modifiers":2}';
            end
          else
            begin
              Down:= '';
              Up  := '';
              Result:= FALSE;
            end;
end;



{-------------------------------------------------------------------------------------------------------------
   KEY PRESSES - see TYPE KEYS in the header
-------------------------------------------------------------------------------------------------------------}
TYPE
  TKeyDef = record
    Code   : string;    { the "code" of the key: the place on the keyboard }
    KeyCode: Integer;   { windowsVirtualKeyCode }
    Plain  : Char;      { what the key types }
    Shifted: Char;      { what it types with Shift; #0 = nothing else }
  end;

CONST
  ShiftBit = 8;   { "modifiers" of Input.dispatchKeyEvent: Alt=1, Ctrl=2, Meta/Command=4, Shift=8 (Puppeteer's #modifierBit, Input.ts lines 85-99) }

  { The keys of a US keyboard that type a character, without the letters (charKey makes those). Puppeteer's USKeyboardLayout: Space line 343, Digit0-9 lines 437-446, punctuation lines 543-554. }
  KeyDefs: array[0..21] of TKeyDef = (
    (Code: 'Space';        KeyCode: 32;  Plain: ' ';  Shifted: #0),
    (Code: 'Digit0';       KeyCode: 48;  Plain: '0';  Shifted: ')'),
    (Code: 'Digit1';       KeyCode: 49;  Plain: '1';  Shifted: '!'),
    (Code: 'Digit2';       KeyCode: 50;  Plain: '2';  Shifted: '@'),
    (Code: 'Digit3';       KeyCode: 51;  Plain: '3';  Shifted: '#'),
    (Code: 'Digit4';       KeyCode: 52;  Plain: '4';  Shifted: '$'),
    (Code: 'Digit5';       KeyCode: 53;  Plain: '5';  Shifted: '%'),
    (Code: 'Digit6';       KeyCode: 54;  Plain: '6';  Shifted: '^'),
    (Code: 'Digit7';       KeyCode: 55;  Plain: '7';  Shifted: '&'),
    (Code: 'Digit8';       KeyCode: 56;  Plain: '8';  Shifted: '*'),
    (Code: 'Digit9';       KeyCode: 57;  Plain: '9';  Shifted: '('),
    (Code: 'Semicolon';    KeyCode: 186; Plain: ';';  Shifted: ':'),
    (Code: 'Equal';        KeyCode: 187; Plain: '=';  Shifted: '+'),
    (Code: 'Comma';        KeyCode: 188; Plain: ',';  Shifted: '<'),
    (Code: 'Minus';        KeyCode: 189; Plain: '-';  Shifted: '_'),
    (Code: 'Period';       KeyCode: 190; Plain: '.';  Shifted: '>'),
    (Code: 'Slash';        KeyCode: 191; Plain: '/';  Shifted: '?'),
    (Code: 'Backquote';    KeyCode: 192; Plain: '`';  Shifted: '~'),
    (Code: 'BracketLeft';  KeyCode: 219; Plain: '[';  Shifted: '{'),
    (Code: 'Backslash';    KeyCode: 220; Plain: '\';  Shifted: '|'),
    (Code: 'BracketRight'; KeyCode: 221; Plain: ']';  Shifted: '}'),
    (Code: 'Quote';        KeyCode: 222; Plain: ''''; Shifted: '"'));

  { Puppeteer's ShiftLeft (line 322). Its key-down carries the Shift bit already, its key-up none (Input.ts lines 67 and 158). }
  ShiftDown = '{"type":"rawKeyDown","modifiers":8,"windowsVirtualKeyCode":16,"code":"ShiftLeft","key":"Shift","autoRepeat":false,"location":1,"isKeypad":false}';
  ShiftUp   = '{"type":"keyUp","modifiers":0,"windowsVirtualKeyCode":16,"code":"ShiftLeft","key":"Shift","location":1,"isKeypad":false}';

  DispatchKey = 'Input.dispatchKeyEvent';


{ The key that types C on a US keyboard, and whether Shift is held for it. FALSE for a character that no key types (an emoji, a letter with an accent, a control character such as Tab). }
function charKey(C: Char; OUT Code: string; OUT KeyCode: Integer; OUT Shifted: Boolean): Boolean;
VAR i: Integer;
begin
  Code   := '';
  KeyCode:= 0;
  Shifted:= FALSE;

  if CharInSet(C, ['a'..'z', 'A'..'Z']) then
    begin
      KeyCode:= Ord(UpCase(C));   { KeyA = 65 ... KeyZ = 90 (Puppeteer lines 447-472) }
      Code   := 'Key' + UpCase(C);
      Shifted:= CharInSet(C, ['A'..'Z']);
      EXIT(TRUE);
    end;

  for i:= Low(KeyDefs) to High(KeyDefs) do
    if (C = KeyDefs[i].Plain) OR ((KeyDefs[i].Shifted <> #0) AND (C = KeyDefs[i].Shifted)) then
      begin
        Code   := KeyDefs[i].Code;
        KeyCode:= KeyDefs[i].KeyCode;
        Shifted:= C <> KeyDefs[i].Plain;
        EXIT(TRUE);
      end;

  Result:= FALSE;
end;


{ The DevTools calls of one part of TypeKeys, in the order they go out, all to Methods' methods with Params' parameters.
  HoldAt: the index of the call that waits the hold (the key-up of the character), or -1 for a part that goes in with Input.insertText.
  Presses: how many of the calls are a key-down. TypeKeys counts with it, and the queue is built with it, so the two cannot differ. }
procedure keyPartCalls(CONST Part: string; OUT Methods, Params: TStringDynArray; OUT HoldAt, Presses: Integer);
VAR
  Code, Key, Fields, Down, Up, Mods: string;
  KeyCode: Integer;
  Shifted: Boolean;
begin
  if Part = #10 then
    begin
      keyEvents('Enter', Down, Up);
      Methods:= [DispatchKey, DispatchKey];
      Params := [Down, Up];
      HoldAt := 1;
      Presses:= 1;
      EXIT;
    end;

  if (Length(Part) = 1) AND charKey(Part[1], Code, KeyCode, Shifted) then
    begin
      if Shifted
      then Mods:= IntToStr(ShiftBit)
      else Mods:= '0';
      Key   := TPageDriver.JsString(Part);
      Fields:= '"windowsVirtualKeyCode":' + IntToStr(KeyCode) + ',"code":"' + Code + '","key":' + Key;
      Down  := '{"type":"keyDown","modifiers":' + Mods + ',' + Fields + ',"text":' + Key + ',"unmodifiedText":' + Key + ',"autoRepeat":false,"location":0,"isKeypad":false}';
      Up    := '{"type":"keyUp","modifiers":'   + Mods + ',' + Fields + ',"location":0,"isKeypad":false}';
      if Shifted then
        begin
          Methods:= [DispatchKey, DispatchKey, DispatchKey, DispatchKey];
          Params := [ShiftDown, Down, Up, ShiftUp];
          HoldAt := 2;
          Presses:= 2;
        end
      else
        begin
          Methods:= [DispatchKey, DispatchKey];
          Params := [Down, Up];
          HoldAt := 1;
          Presses:= 1;
        end;
      EXIT;
    end;

  Methods:= ['Input.insertText'];
  Params := ['{"text":' + TPageDriver.JsString(Part) + '}'];
  HoldAt := -1;
  Presses:= 0;
end;


{ InsertText with imKeyPress: LF for each line break (CR LF, LF or CR), else one character each, a surrogate pair staying together }
function keyParts(CONST Text: string): TStringDynArray;
VAR
  S: string;
  i, N: Integer;
begin
  S:= ReplaceEnters(Text, #10);
  SetLength(Result, Length(S));
  N:= 0;
  i:= 1;
  while i <= Length(S) do
    begin
      if (S[i] >= #$D800) AND (S[i] <= #$DBFF) AND (i < Length(S)) AND (S[i+1] >= #$DC00) AND (S[i+1] <= #$DFFF) then
        begin
          Result[N]:= Copy(S, i, 2);
          Inc(i, 2);
        end
      else
        begin
          Result[N]:= S[i];
          Inc(i);
        end;
      Inc(N);
    end;
  SetLength(Result, N);
end;



{-------------------------------------------------------------------------------------------------------------
   MOUSE PATH - see MOVE POINTER in the header
-------------------------------------------------------------------------------------------------------------}

{ Count points on the quadratic curve from X0,Y0 to X1,Y1, spaced by smoothstep. The control point lies BendPermille/1000 of the line's length beside its middle.
  The last point is exactly X1,Y1. }
function pathPoints(X0, Y0, X1, Y1, BendPermille, Count: Integer): TArray<TPoint>;
VAR
  i: Integer;
  S, T, U, Cx, Cy: Double;
begin
  Cx:= (X0 + X1) / 2 - (Y1 - Y0) * BendPermille / 1000;   { (-dy, dx) is the normal of the line, as long as the line }
  Cy:= (Y0 + Y1) / 2 + (X1 - X0) * BendPermille / 1000;
  SetLength(Result, Count);
  for i:= 1 to Count do
    begin
      S:= i / Count;
      T:= S * S * (3 - 2 * S);
      U:= 1 - T;
      Result[i-1]:= Point(Round(U*U*X0 + 2*U*T*Cx + T*T*X1), Round(U*U*Y0 + 2*U*T*Cy + T*T*Y1));
    end;
  if Count > 0
  then Result[Count-1]:= Point(X1, Y1);
end;


{ An integer field of a script answer; 0 when there is none }
function jsonInt(CONST Json, Name: string): Integer;
VAR Value, Field: TJSONValue;
begin
  Result:= 0;
  Value:= TJSONObject.ParseJSONValue(Json);
  TRY
    if Value is TJSONObject then
      begin
        Field:= TJSONObject(Value).GetValue(Name);
        if Field is TJSONNumber
        then Result:= TJSONNumber(Field).AsInt;
      end;
  FINALLY
    FreeAndNil(Value);
  END;
end;


{ AttachFile, call 1: the expression of Runtime.evaluate. It returns the element itself, not an answer object, so the DevTools answer carries its objectId.
  Every refusal is a thrown Error, which comes back as exceptionDetails. No wrapScript: the exception must reach the answer. }
function attachLocateScript(CONST Selector: string): string;
VAR Sel: string;
begin
  Sel:= TPageDriver.JsString(Selector);
  Result:= '(function(){'+
           'var l=document.querySelectorAll(' + Sel + ');'+
           'if(l.length!==1) throw new Error(l.length+" elements match "+' + Sel + '+", not 1");'+
           'var e=l[0];'+
           'if(e.tagName!=="INPUT"||e.type!=="file") throw new Error("not a file input: "+e.tagName.toLowerCase()+(e.type?" type="+e.type:""));'+
           'return e;})()';
end;


{ Reads the answer of Runtime.evaluate: TRUE with the objectId of its result, or FALSE with the reason it has none.
  A thrown exception comes back as exceptionDetails (cdp-js_protocol.pdl line 1596). The reason is its exception.description, else its text,
  and only the first line: in the measured answers the lines after it are the JavaScript stack. }
function readEvaluateAnswer(CONST Json: string; OUT ObjectId, Reason: string): Boolean;
VAR
  Value, Details, Exc, Res, Field: TJSONValue;
  Cut: Integer;
begin
  ObjectId:= '';
  Reason  := '';

  Value:= TJSONObject.ParseJSONValue(Json);
  TRY
    if NOT (Value is TJSONObject) then
      begin
        Reason:= 'Runtime.evaluate returned ' + Copy(Json, 1, 200);
        EXIT(FALSE);
      end;

    Details:= TJSONObject(Value).GetValue('exceptionDetails');
    if Details is TJSONObject then
      begin
        Field:= NIL;
        Exc:= TJSONObject(Details).GetValue('exception');
        if Exc is TJSONObject
        then Field:= TJSONObject(Exc).GetValue('description');
        if Field = NIL
        then Field:= TJSONObject(Details).GetValue('text');

        if Field <> NIL
        then Reason:= Field.Value
        else Reason:= Copy(Json, 1, 200);

        Cut:= Pos(#10, Reason);
        if Cut > 0
        then Reason:= TrimRight(Copy(Reason, 1, Cut-1));
        EXIT(FALSE);
      end;

    Res:= TJSONObject(Value).GetValue('result');
    if Res is TJSONObject then
      begin
        Field:= TJSONObject(Res).GetValue('objectId');
        if Field is TJSONString
        then ObjectId:= Field.Value;
      end;

    if ObjectId = '' then
      begin
        Reason:= 'Runtime.evaluate returned no objectId: ' + Copy(Json, 1, 200);
        EXIT(FALSE);
      end;

    Result:= TRUE;
  FINALLY
    FreeAndNil(Value);
  END;
end;



{-------------------------------------------------------------------------------------------------------------
   CREATE / DESTROY
-------------------------------------------------------------------------------------------------------------}

constructor TPageDriver.Create(ABrowser: TCustomEdgeBrowser);
begin
  inherited Create;
  Assert(ABrowser <> NIL, 'TPageDriver needs a browser!');
  FBrowser:= ABrowser;
  PollInterval:= DefaultPollInterval;
  FPointerX:= -1;   { no mouse event sent yet }
  FPointerY:= -1;

  FSteps      := TObjectList.Create(TRUE);
  FHandlers   := TObjectList.Create(FALSE);
  FResults    := TDictionary<string, string>.Create;
  FCallMethods:= TStringList.Create;
  FCallParams := TStringList.Create;
  FCallWaits  := TList<Integer>.Create;

  FStepTimer:= TTimer.Create(NIL);
  FStepTimer.Enabled:= FALSE;
  FStepTimer.OnTimer:= stepTimeOut;

  FDelayTimer:= TTimer.Create(NIL);
  FDelayTimer.Enabled:= FALSE;
  FDelayTimer.OnTimer:= delayFire;

  { Ours for as long as we live. See "One driver per browser" in the header. }
  FBrowser.OnCreateWebViewCompleted:= browserCreated;
end;


destructor TPageDriver.Destroy;
VAR
  i: Integer;
  Handler: ICoreWebView2CallDevToolsProtocolMethodCompletedHandler;
begin
  stopAll;

  { # Auto-attach off (USER AGENT OVERRIDE in the header). Before the loop below, so the loop also disarms the handler of its answer.
      The receiver is the test, not FAttachOn: FAttachOn is set by the answer, and a run that ended before the answer (Cancel, a time-out) leaves auto-attach on in the browser. }
  if (FAttachRecv <> NIL) AND (FBrowser <> NIL) AND (FBrowser.DefaultInterface <> NIL) then
    begin
      Handler:= TAnswerHandler.Create(Self, 0);   { held in a variable, never passed as a temporary }
      FBrowser.DefaultInterface.CallDevToolsProtocolMethod(AutoAttachMethod, AutoAttachOff, Handler);
      Handler:= NIL;
    end;

  { See trap 3. The handlers first, so the navigation handler that remove_NavigationCompleted releases below finds a NIL driver.
    FHandlers is NIL when the constructor raised before it made the list. }
  if FHandlers <> NIL then
    for i:= 0 to FHandlers.Count-1 do
      TDriverHandler(FHandlers[i]).FDriver:= NIL;

  if FBrowser <> NIL then
    begin
      FBrowser.OnCreateWebViewCompleted:= NIL;
      if FNavHooked AND (FBrowser.DefaultInterface <> NIL)
      then FBrowser.DefaultInterface.remove_NavigationCompleted(FNavToken);
    end;

  if FAttachRecv <> NIL then
    begin
      FAttachRecv.remove_DevToolsProtocolEventReceived(FAttachToken);
      FAttachRecv:= NIL;
    end;

  FreeAndNil(FStepTimer);
  FreeAndNil(FDelayTimer);
  FreeAndNil(FCallWaits);
  FreeAndNil(FCallParams);
  FreeAndNil(FCallMethods);
  FreeAndNil(FResults);
  FreeAndNil(FHandlers);
  FreeAndNil(FSteps);
  inherited;
end;



{-------------------------------------------------------------------------------------------------------------
   BUILDING THE QUEUE
-------------------------------------------------------------------------------------------------------------}

function TPageDriver.addStep(Kind: TStepKind; CONST Name, Target: string; TimeOut: Integer): TDriverStep;
begin
  Assert(NOT FBusy, 'TPageDriver: a step cannot be added while the queue runs!');
  Result:= TDriverStep.Create;
  Result.Kind   := Kind;
  Result.Name   := Name;
  Result.Target := Target;
  Result.TimeOut:= TimeOut;
  FSteps.Add(Result);
end;


procedure TPageDriver.Clear;
begin
  Assert(NOT FBusy, 'TPageDriver.Clear: the queue still runs. Call Cancel first.');
  FSteps.Clear;
  FResults.Clear;
end;


procedure TPageDriver.Navigate(CONST Url: string; TimeOut: Integer);
begin
  addStep(skNavigate, 'Navigate ' + Url, Url, TimeOut);
end;


procedure TPageDriver.WaitFor(CONST Selector: string; TimeOut: Integer);
begin
  addStep(skWaitFor, 'WaitFor ' + Selector, Selector, TimeOut);
end;


procedure TPageDriver.WaitGone(CONST Selector: string; TimeOut: Integer);
begin
  addStep(skWaitGone, 'WaitGone ' + Selector, Selector, TimeOut);
end;


procedure TPageDriver.WaitUntil(CONST Name, JsCondition: string; TimeOut: Integer);
begin
  addStep(skWaitUntil, Name, JsCondition, TimeOut);
end;


procedure TPageDriver.WaitClickable(CONST Selector: string; TimeOut: Integer);
begin
  addStep(skWaitClickable, 'WaitClickable ' + Selector, Selector, TimeOut);
end;


procedure TPageDriver.RunScript(CONST Name, JavaScript: string; TimeOut: Integer);
begin
  addStep(skRunScript, Name, JavaScript, TimeOut);
end;


procedure TPageDriver.RunIsolated(CONST Name, JavaScript: string; TimeOut: Integer= 10000);
begin
  addStep(skRunIsolated, Name, JavaScript, TimeOut);
end;


procedure TPageDriver.ReadText(CONST Name, Selector: string; TimeOut: Integer);
begin
  addStep(skReadText, Name, Selector, TimeOut);
end;


procedure TPageDriver.InsertText(CONST Selector, Text: string; Mode: TInsertMode; TimeOut: Integer);
VAR Step: TDriverStep;
begin
  Step:= addStep(skInsertText, 'InsertText ' + Selector + ' ' + InsertModeNames[Mode], Selector, TimeOut);
  Step.Text      := Text;
  Step.InsertMode:= Mode;
end;


{ The time-out of a step that sends Calls DevTools calls and waits WaitsMs in all, in Waits waits above 0 (TYPE KEYS in the header).
  A TimeOut near MaxInt ("no limit") stays at MaxInt: an Integer sum would overflow, and a negative interval ends the step after 1 ms (restartTimer). }
function totalTimeOut(TimeOut, WaitsMs, Calls, Waits: Integer): Integer;
VAR Total: Int64;
begin
  Total:= Int64(TimeOut) + WaitsMs + Int64(Calls) * KeyCallMs + Int64(Waits) * TimerTickMs;
  if Total > MaxInt
  then Result:= MaxInt
  else Result:= Integer(Total);
end;


{ TYPE TEXT in the header }
procedure TPageDriver.TypeText(CONST Selector: string; CONST Texts: TStringDynArray; CONST PausesMs: TIntegerDynArray; TimeOut: Integer);
VAR
  Step: TDriverStep;
  i, Sum, Calls, Waits: Integer;
begin
  if Length(Texts) <> Length(PausesMs)
  then raise EArgumentException.Create('TPageDriver.TypeText: ' + IntToStr(Length(Texts)) + ' parts but ' + IntToStr(Length(PausesMs)) + ' pauses');

  Sum:= 0;
  Calls:= 0;
  Waits:= 0;
  for i:= 0 to High(Texts) do
    begin
      if (Texts[i] <> #10) AND ((Pos(#10, Texts[i]) > 0) OR (Pos(#13, Texts[i]) > 0))
      then raise EArgumentException.Create('TPageDriver.TypeText: part ' + IntToStr(i) + ' holds a line break; a line break is a part of its own (exactly LF)');
      if PausesMs[i] < 0
      then raise EArgumentException.Create('TPageDriver.TypeText: pause ' + IntToStr(i) + ' is negative');
      Inc(Sum, PausesMs[i]);
      if PausesMs[i] > 0 then Inc(Waits);
      if Texts[i] = #10
      then Inc(Calls, 2)    { an Enter: keyDown and keyUp }
      else Inc(Calls);      { Input.insertText }
    end;

  Step:= addStep(skTypeText, 'TypeText ' + Selector + ' in ' + IntToStr(Length(Texts)) + ' parts, ' + IntToStr(Sum) + ' ms of pauses', Selector, totalTimeOut(TimeOut, Sum, Calls, Waits));
  Step.Texts := Copy(Texts);
  Step.Pauses:= Copy(PausesMs);
end;


{ TYPE KEYS in the header. The step's name says how many keys go down, so a log can be held against what the page recorded. }
procedure TPageDriver.TypeKeys(CONST Selector: string; CONST Keys: TStringDynArray; CONST GapsMs, HoldsMs: TIntegerDynArray; TimeOut: Integer);
VAR
  Step: TDriverStep;
  Methods, Params: TStringDynArray;
  i, HoldAt, Presses, AllPresses, Inserts, Calls, Waits, Sum: Integer;
begin
  if (Length(Keys) <> Length(GapsMs)) OR (Length(Keys) <> Length(HoldsMs))
  then raise EArgumentException.Create('TPageDriver.TypeKeys: ' + IntToStr(Length(Keys)) + ' keys but ' + IntToStr(Length(GapsMs)) + ' gaps and ' + IntToStr(Length(HoldsMs)) + ' holds');

  Sum:= 0;
  Calls:= 0;
  Waits:= 0;
  AllPresses:= 0;
  Inserts:= 0;
  for i:= 0 to High(Keys) do
    begin
      if Keys[i] = ''
      then raise EArgumentException.Create('TPageDriver.TypeKeys: key ' + IntToStr(i) + ' is empty');
      if (Keys[i] <> #10) AND ((Pos(#10, Keys[i]) > 0) OR (Pos(#13, Keys[i]) > 0))
      then raise EArgumentException.Create('TPageDriver.TypeKeys: key ' + IntToStr(i) + ' holds a line break; a line break is a key of its own (exactly LF)');
      if (GapsMs[i] < 0) OR (HoldsMs[i] < 0)
      then raise EArgumentException.Create('TPageDriver.TypeKeys: the gap or the hold of key ' + IntToStr(i) + ' is negative');

      keyPartCalls(Keys[i], Methods, Params, HoldAt, Presses);
      Inc(Calls, Length(Methods));
      Inc(AllPresses, Presses);
      if HoldAt < 0 then Inc(Inserts);

      Inc(Sum, GapsMs[i]);
      if GapsMs[i] > 0 then Inc(Waits);
      if HoldAt >= 0 then
        begin
          Inc(Sum, HoldsMs[i]);
          if HoldsMs[i] > 0 then Inc(Waits);
        end;
    end;

  Step:= addStep(skTypeKeys, 'TypeKeys ' + Selector + ': ' + IntToStr(Length(Keys)) + ' parts, ' + IntToStr(AllPresses) + ' key presses, ' + IntToStr(Inserts) + ' inserted texts, '
                 + IntToStr(Calls) + ' calls, ' + IntToStr(Sum) + ' ms of gaps and holds', Selector, totalTimeOut(TimeOut, Sum, Calls, Waits));
  Step.Texts := Copy(Keys);
  Step.Pauses:= Copy(GapsMs);
  Step.Holds := Copy(HoldsMs);
end;


procedure TPageDriver.Click(CONST Selector: string; Mode: TClickMode; TimeOut: Integer);
VAR Step: TDriverStep;
begin
  Step:= addStep(skClick, 'Click ' + Selector + ' ' + ClickModeNames[Mode], Selector, TimeOut);
  Step.ClickMode:= Mode;
end;


procedure TPageDriver.MovePointer(CONST Selector: string; XPermille, YPermille, BendPermille: Integer; CONST WaitsMs: TIntegerDynArray; TimeOut: Integer);
VAR
  Step: TDriverStep;
  W, Sum, Waits: Integer;
begin
  if (XPermille < 0) OR (XPermille > 1000) OR (YPermille < 0) OR (YPermille > 1000)
  then raise EArgumentException.Create('TPageDriver.MovePointer: the point ' + IntToStr(XPermille) + ',' + IntToStr(YPermille) + ' lies outside 0..1000');
  if Length(WaitsMs) = 0
  then raise EArgumentException.Create('TPageDriver.MovePointer: a path needs at least one point');

  Sum:= 0;
  Waits:= 0;
  for W in WaitsMs do
    begin
      if W < 0
      then raise EArgumentException.Create('TPageDriver.MovePointer: a wait is negative');
      Inc(Sum, W);
      if W > 0 then Inc(Waits);
    end;

  Step:= addStep(skMovePointer, 'MovePointer ' + Selector + ': ' + IntToStr(Length(WaitsMs)) + ' points, ' + IntToStr(Sum) + ' ms', Selector,
                 totalTimeOut(TimeOut, Sum, Length(WaitsMs), Waits));
  Step.Pauses:= Copy(WaitsMs);
  Step.PointX:= XPermille;
  Step.PointY:= YPermille;
  Step.Bend  := BendPermille;
end;


procedure TPageDriver.PressPointer(CONST Selector: string; HoldMs: Integer; TimeOut: Integer);
VAR Step: TDriverStep;
begin
  if HoldMs < 0
  then raise EArgumentException.Create('TPageDriver.PressPointer: the hold is negative');

  Step:= addStep(skPressPointer, 'PressPointer ' + Selector + ': hold ' + IntToStr(HoldMs) + ' ms', Selector, totalTimeOut(TimeOut, HoldMs, 2, 1));
  Step.HoldMs:= HoldMs;
end;


{ WHEEL in the header. The step's name says how many events go out and how far they scroll, so a log can be held against what the page recorded. }
procedure TPageDriver.Wheel(CONST DeltasY, WaitsMs: TIntegerDynArray; TimeOut: Integer);
VAR
  Step: TDriverStep;
  i, Sum, Waits, DeltaSum: Integer;
begin
  if Length(DeltasY) <> Length(WaitsMs)
  then raise EArgumentException.Create('TPageDriver.Wheel: ' + IntToStr(Length(DeltasY)) + ' deltas but ' + IntToStr(Length(WaitsMs)) + ' waits');
  if Length(DeltasY) = 0
  then raise EArgumentException.Create('TPageDriver.Wheel: no wheel event');

  Sum:= 0;
  Waits:= 0;
  DeltaSum:= 0;
  for i:= 0 to High(DeltasY) do
    begin
      if DeltasY[i] = 0
      then raise EArgumentException.Create('TPageDriver.Wheel: delta ' + IntToStr(i) + ' is 0');
      if WaitsMs[i] < 0
      then raise EArgumentException.Create('TPageDriver.Wheel: wait ' + IntToStr(i) + ' is negative');
      Inc(Sum, WaitsMs[i]);
      Inc(DeltaSum, DeltasY[i]);
      if WaitsMs[i] > 0 then Inc(Waits);
    end;

  Step:= addStep(skWheel, 'Wheel: ' + IntToStr(Length(DeltasY)) + ' events, deltaY sum ' + IntToStr(DeltaSum) + ', ' + IntToStr(Sum) + ' ms', '',
                 totalTimeOut(TimeOut, Sum, Length(DeltasY), Waits));
  Step.Deltas:= Copy(DeltasY);
  Step.Pauses:= Copy(WaitsMs);
end;


procedure TPageDriver.PressKey(CONST Key: string);
VAR Down, Up: string;
begin
  if NOT keyEvents(Key, Down, Up)
  then raise EArgumentException.Create('TPageDriver.PressKey: unknown key "' + Key + '". Known keys: Enter, Escape, Tab, Backspace, SelectAll.');

  addStep(skPressKey, 'PressKey ' + Key, Key, PressKeyTimeOut);
end;


procedure TPageDriver.Focus(CONST Selector: string; TimeOut: Integer);
begin
  addStep(skFocus, 'Focus ' + Selector, Selector, TimeOut);
end;


procedure TPageDriver.AttachFile(CONST Selector, FilePath: string; TimeOut: Integer);
VAR Step: TDriverStep;
begin
  Step:= addStep(skAttachFile, 'AttachFile ' + Selector, Selector, TimeOut);
  Step.Text:= ExpandFileName(FilePath);   { DOM.setFileInputFiles always gets a full path, never one that depends on a current folder }
end;


procedure TPageDriver.InterceptFileChooser(Enabled: Boolean);
VAR Step: TDriverStep;
begin
  if Enabled then
    begin
      Step:= addStep(skDevTools, 'Page.enable', 'Page.enable', PressKeyTimeOut);
      Step.Text:= '{}';
    end;
  Step:= addStep(skDevTools, 'InterceptFileChooser ' + BoolToStr(Enabled, TRUE), 'Page.setInterceptFileChooserDialog', PressKeyTimeOut);
  if Enabled
  then Step.Text:= '{"enabled":true}'
  else Step.Text:= '{"enabled":false}';
end;


procedure TPageDriver.Pause(Ms: Integer);
begin
  addStep(skPause, 'Pause ' + IntToStr(Ms) + ' ms', '', Ms);
end;



{-------------------------------------------------------------------------------------------------------------
   RUN / CANCEL / RESULTS
-------------------------------------------------------------------------------------------------------------}

procedure TPageDriver.Run;
begin
  Assert(NOT FBusy, 'TPageDriver.Run: the queue already runs!');
  FBusy    := TRUE;
  FStarting:= FALSE;
  FRemade  := FALSE;
  FIndex   := -1;
  Inc(FTicket);

  if FBrowser.BrowserControlState = TCustomEdgeBrowser.TBrowserControlState.Created then
    begin
      startQueue;
      EXIT;
    end;

  { # Browser start }
  { The first Run creates the WebView. browserCreated follows - synchronously when CreateWebView fails at once (Vcl.Edge.pas line 1965). }
  FStarting := TRUE;
  FStepStart:= GetTickCount64;
  doLog('Starting the WebView2 browser');
  restartTimer(FStepTimer, BrowserStartTimeOut);
  if FBrowser.BrowserControlState <> TCustomEdgeBrowser.TBrowserControlState.Creating
  then FBrowser.CreateWebView;
end;


procedure TPageDriver.Cancel;
begin
  if FBusy then doLog('Cancelled');
  stopAll;
end;


function TPageDriver.ResultOf(CONST Name: string): string;
begin
  if NOT FResults.TryGetValue(Name, Result)
  then Result:= '';
end;


function TPageDriver.Busy: Boolean;
begin
  Result:= FBusy;
end;


class function TPageDriver.JsString(CONST S: string): string;
begin
  Result:= LightVcl.Internet.Browser.JsString(S);
end;



{-------------------------------------------------------------------------------------------------------------
   BROWSER
-------------------------------------------------------------------------------------------------------------}

{ Vcl.Edge calls this from inside a WebView2 completion handler, so an exception must not leave it (trap 4). }
procedure TPageDriver.browserCreated(Sender: TCustomEdgeBrowser; AResult: HResult);
VAR Info: string;
begin
  { Every success announces a NEW WebView. Vcl.Edge makes one again when the window handle of the browser is recreated (TCustomEdgeBrowser.CreateWnd), or on ReinitializeWebView.
    Whatever this driver registered in the old one is gone with it: Run sends the document script, the override and the auto-attach again, and a Navigate step hooks its handler again.
    A queue that runs at that moment does not send the first three again: see startNavigate. }
  if Winapi.Windows.Succeeded(AResult) then
    begin
      FNavHooked := FALSE;
      FDocSent   := '';
      FUaSent    := '';
      FAttachOn  := FALSE;
      FAttachRecv:= NIL;
      FPointerX  := -1;
      FPointerY  := -1;
      FPressSel  := '';
      FRemade    := FBusy AND NOT FStarting;
    end;

  if NOT FStarting then EXIT;   { not started by Run, or after a Cancel or a time-out }

  TRY
    FStarting:= FALSE;
    FStepTimer.Enabled:= FALSE;

    if Winapi.Windows.Failed(AResult) then
      begin
        Info:= 'WebView2 could not be created. HRESULT $' + IntToHex(AResult, 8) + '. ' + BrowserHint;
        doLog('FAILED: ' + StepBrowserStart + ': ' + Info);
        failRun(StepBrowserStart, Info);
        EXIT;
      end;

    doLog('The WebView2 browser started in ' + elapsedMs + ' ms. Runtime version ' + FBrowser.BrowserVersionInfo);
    startQueue;
  EXCEPT
    if Assigned(ApplicationHandleException)
    then ApplicationHandleException(Self)
    else RAISE;
  END;
end;


{ The browser exists. The user-agent override goes first when it changed or its auto-attach is not on yet (USER AGENT OVERRIDE in the header), then the first step.
  The first step always starts through the timer, so it never runs inside the WebView2 handler that called browserCreated.
  The override call itself is sent at once; its answer arrives later, in its own handler. }
procedure TPageDriver.startQueue;
begin
  if (DocumentScript <> '') AND (DocumentScript <> FDocSent)
  then sendDocumentScript   { its answer calls startQueue again }
  else
    if (UserAgentOverride <> '') AND ((UserAgentOverride <> FUaSent) OR NOT FAttachOn)
    then sendUserAgent
    else delay(0, daNextStep);
end;


{ DOCUMENT SCRIPT in the header. It shares the state of the user-agent override (FUaSending), because no step is current yet. }
procedure TPageDriver.sendDocumentScript;
VAR
  Handler: ICoreWebView2AddScriptToExecuteOnDocumentCreatedCompletedHandler;
  HR: HResult;
begin
  if FBrowser.DefaultInterface = NIL then
    begin
      doLog('FAILED: ' + StepDocumentScript + ': the browser has no WebView');
      failRun(StepDocumentScript, 'the browser has no WebView');
      EXIT;
    end;

  FUaSending:= TRUE;
  FUaCall   := DocScriptCall;
  FStepStart:= GetTickCount64;
  Inc(FTicket);
  doLog('Registering the document script (' + IntToStr(Length(DocumentScript)) + ' characters)');
  restartTimer(FStepTimer, UserAgentTimeOut);

  Handler:= TAnswerHandler.Create(Self, FTicket);   { held in a variable, never passed as a temporary }
  HR:= FBrowser.DefaultInterface.AddScriptToExecuteOnDocumentCreated(PWideChar(DocumentScript), Handler);
  if Winapi.Windows.Failed(HR)
  then failUserAgent(DocScriptCall + ' was refused. HRESULT $' + IntToHex(HR, 8));
end;


{ Has its own state (FUaSending), because no step is current yet: FIndex is -1, and current would assert. }
procedure TPageDriver.sendUserAgent;
VAR
  Handler: ICoreWebView2CallDevToolsProtocolMethodCompletedHandler;
  HR: HResult;
begin
  FUaCall:= 'Emulation.setUserAgentOverride';   { before the test below: failUserAgent takes the step name from it }
  if FBrowser.DefaultInterface = NIL then
    begin
      failUserAgent('the browser has no WebView');
      EXIT;
    end;

  FUaSending:= TRUE;
  FStepStart:= GetTickCount64;
  Inc(FTicket);
  doLog('Sending Emulation.setUserAgentOverride ' + UserAgentOverride);
  restartTimer(FStepTimer, UserAgentTimeOut);

  Handler:= TAnswerHandler.Create(Self, FTicket);   { held in a variable, never passed as a temporary }
  HR:= FBrowser.DefaultInterface.CallDevToolsProtocolMethod('Emulation.setUserAgentOverride', PWideChar(UserAgentOverride), Handler);
  if Winapi.Windows.Failed(HR)
  then failUserAgent('CallDevToolsProtocolMethod refused Emulation.setUserAgentOverride. HRESULT $' + IntToHex(HR, 8));
end;


{ A failed call is final: the run stops, so no page ever sees the browser's own identity when the caller asked for another one.
  On a failure WebView2 puts its information about the error into the answer JSON (https://learn.microsoft.com/en-us/microsoft-edge/webview2/reference/win32/icorewebview2, CallDevToolsProtocolMethod). }
procedure TPageDriver.userAgentAnswered(ErrorCode: HResult; CONST Json: string);
begin
  FStepTimer.Enabled:= FALSE;

  if Winapi.Windows.Failed(ErrorCode) then
    begin
      failUserAgent('WebView2 answered ' + FUaCall + ' with HRESULT $' + IntToHex(ErrorCode, 8) + ': ' + Json);
      EXIT;
    end;

  if FUaCall = DocScriptCall then
    begin
      FDocSent  := DocumentScript;
      FUaSending:= FALSE;
      Inc(FTicket);
      doLog('The document script is registered after ' + elapsedMs + ' ms. Its id: ' + Json);
      startQueue;   { the user-agent override, or the first step }
      EXIT;
    end;

  if FUaCall = AutoAttachMethod then
    begin
      FAttachOn:= TRUE;
      doLog('Auto-attach is on after ' + elapsedMs + ' ms: each new worker, service worker and frame of another site gets the override too. Answer: ' + Json);
    end
  else
    begin
      FUaSent:= UserAgentOverride;
      doLog('The user-agent override is in place after ' + elapsedMs + ' ms. Answer: ' + Json);
      if NOT FAttachOn then
        begin
          sendAutoAttach;   { its answer comes back here }
          EXIT;
        end;
    end;

  FUaSending:= FALSE;
  Inc(FTicket);
  delay(0, daNextStep);
end;


procedure TPageDriver.failUserAgent(CONST Info: string);
VAR StepName: string;
begin
  if FUaCall = DocScriptCall
  then StepName:= StepDocumentScript
  else StepName:= StepUserAgent;
  FUaSending:= FALSE;
  doLog('FAILED: ' + StepName + ': ' + Info);
  failRun(StepName, Info);
end;


{ The second part of the override, once per WebView (USER AGENT OVERRIDE in the header). FUaSending stays TRUE, so its answer comes back to userAgentAnswered. }
procedure TPageDriver.sendAutoAttach;
VAR
  Handler: ICoreWebView2CallDevToolsProtocolMethodCompletedHandler;
  EventHandler: ICoreWebView2DevToolsProtocolEventReceivedEventHandler;
  Receiver: ICoreWebView2DevToolsProtocolEventReceiver;
  WebView11: ICoreWebView2_11;
  HR: HResult;
begin
  FUaCall:= AutoAttachMethod;

  { A target that attaches waits paused until it is resumed in its own session, so no auto-attach without CallDevToolsProtocolMethodForSession. }
  if NOT Supports(FBrowser.DefaultInterface, ICoreWebView2_11, WebView11) then
    begin
      failUserAgent('the WebView2 runtime has no ICoreWebView2_11, so the driver could not resume an attached target');
      EXIT;
    end;

  { # The event handler first, so no attach is missed }
  if FAttachRecv = NIL then
    begin
      HR:= FBrowser.DefaultInterface.GetDevToolsProtocolEventReceiver('Target.attachedToTarget', Receiver);
      if Winapi.Windows.Succeeded(HR) then
        begin
          EventHandler:= TAttachHandler.Create(Self, 0);   { held in a variable, never passed as a temporary }
          HR:= Receiver.add_DevToolsProtocolEventReceived(EventHandler, FAttachToken);
        end;
      if Winapi.Windows.Failed(HR) then
        begin
          failUserAgent('Cannot register the handler of Target.attachedToTarget. HRESULT $' + IntToHex(HR, 8));
          EXIT;
        end;
      FAttachRecv:= Receiver;
    end;

  { # The call }
  FStepStart:= GetTickCount64;
  Inc(FTicket);
  doLog('Sending ' + AutoAttachMethod + ' ' + AutoAttachOn);
  restartTimer(FStepTimer, UserAgentTimeOut);

  Handler:= TAnswerHandler.Create(Self, FTicket);   { held in a variable, never passed as a temporary }
  HR:= FBrowser.DefaultInterface.CallDevToolsProtocolMethod(AutoAttachMethod, AutoAttachOn, Handler);
  if Winapi.Windows.Failed(HR)
  then failUserAgent('CallDevToolsProtocolMethod refused ' + AutoAttachMethod + '. HRESULT $' + IntToHex(HR, 8));
end;


{ Target.attachedToTarget (USER AGENT OVERRIDE in the header).
  It also arrives between two runs, because the page makes its workers and frames whenever it likes, and each one waits paused until it is resumed here.
  The four calls go out one right after the other, with no wait for an answer. }
procedure TPageDriver.targetAttached(CONST Json: string);
VAR
  Value: TJSONValue;
  SessionId, What: string;
  WebView11: ICoreWebView2_11;
begin
  Assert(FUaSent <> '', 'TPageDriver: a target attached before the page had its override!');

  Value:= TJSONObject.ParseJSONValue(Json);
  TRY
    if (Value = NIL) OR NOT Value.TryGetValue<string>('sessionId', SessionId) OR (SessionId = '') then
      begin
        doLog('FAILED: Target.attachedToTarget names no session: ' + Copy(Json, 1, 300));
        EXIT;
      end;
    What:= Value.GetValue<string>('targetInfo.type', '?') + ' ' + Value.GetValue<string>('targetInfo.url', '');
  FINALLY
    FreeAndNil(Value);
  END;

  if NOT Supports(FBrowser.DefaultInterface, ICoreWebView2_11, WebView11) then
    begin
      doLog('FAILED: attached to ' + What + ', but the browser has no ICoreWebView2_11 to resume it');
      EXIT;
    end;

  doLog('Attached to ' + What + ': sending the user-agent override, then resuming it');
  sendToSession(WebView11, SessionId, What, 'Emulation.setUserAgentOverride', FUaSent);
  sendToSession(WebView11, SessionId, What, 'Network.setUserAgentOverride', FUaSent);
  sendToSession(WebView11, SessionId, What, AutoAttachMethod, AutoAttachOn);
  sendToSession(WebView11, SessionId, What, 'Runtime.runIfWaitingForDebugger', '{}');
end;


procedure TPageDriver.sendToSession(CONST WebView11: ICoreWebView2_11; CONST SessionId, What, Method, Params: string);
VAR
  Handler: ICoreWebView2CallDevToolsProtocolMethodCompletedHandler;
  HR: HResult;
begin
  Handler:= TSessionHandler.Create(Self, Method, What);   { held in a variable, never passed as a temporary }
  HR:= WebView11.CallDevToolsProtocolMethodForSession(PWideChar(SessionId), PWideChar(Method), PWideChar(Params), Handler);
  if Winapi.Windows.Failed(HR)
  then doLog('FAILED: CallDevToolsProtocolMethodForSession refused ' + Method + ' for ' + What + '. HRESULT $' + IntToHex(HR, 8));
end;


{ Only logged: a target may end before its answers arrive, and the run of the page does not depend on it. }
procedure TPageDriver.sessionAnswered(CONST Method, What: string; ErrorCode: HResult; CONST Json: string);
begin
  if Winapi.Windows.Failed(ErrorCode)
  then doLog('FAILED: ' + Method + ' for ' + What + ': WebView2 answered with HRESULT $' + IntToHex(ErrorCode, 8) + ': ' + Copy(Json, 1, 300))
  else
    if Method = 'Runtime.runIfWaitingForDebugger'
    then doLog('Resumed ' + What);
end;


{ Registers TNavHandler (trap 2). Only possible once the WebView exists: DefaultInterface is NIL before that. }
function TPageDriver.hookNavigation: Boolean;
VAR
  Handler: ICoreWebView2NavigationCompletedEventHandler;
  HR: HResult;
begin
  { Before the test of FNavHooked: while Vcl.Edge makes the WebView again (browserCreated), FNavHooked still speaks of the old one and DefaultInterface is NIL. }
  if FBrowser.DefaultInterface = NIL then
    begin
      failStep('the browser has no WebView');
      EXIT(FALSE);
    end;

  if FNavHooked then EXIT(TRUE);

  Handler:= TNavHandler.Create(Self, 0);   { held in a variable, never passed as a temporary, so its reference count is 1 during the call }
  HR:= FBrowser.DefaultInterface.add_NavigationCompleted(Handler, FNavToken);
  if Winapi.Windows.Failed(HR) then
    begin
      failStep('Cannot register the navigation handler. HRESULT $' + IntToHex(HR, 8));
      EXIT(FALSE);
    end;

  FNavHooked:= TRUE;
  Result:= TRUE;
end;


{ See trap 2 in the header. }
procedure TPageDriver.navigationCompleted(IsSuccess: Boolean; WebErrorStatus: COREWEBVIEW2_WEB_ERROR_STATUS; HttpStatus: Integer);
begin
  if NOT FBusy OR NOT FWaitingNav then EXIT;

  if IsSuccess then
    begin
      FWaitingNav:= FALSE;
      doLog(stepLabel + ': navigation completed, HTTP status ' + IntToStr(HttpStatus));
      finishStep;
    end
  else
    begin
      FLastSeen:= 'navigation failed, HTTP status ' + IntToStr(HttpStatus) + ', WebErrorStatus ' + IntToStr(Ord(WebErrorStatus));
      doLog(stepLabel + ': ' + FLastSeen + ' (not final: a later navigation may still succeed)');
    end;
end;



{-------------------------------------------------------------------------------------------------------------
   THE STEPS
-------------------------------------------------------------------------------------------------------------}

procedure TPageDriver.delay(Ms: Integer; Action: TDelayAction);
begin
  FDelayAction:= Action;
  restartTimer(FDelayTimer, Ms);
end;


procedure TPageDriver.delayFire(Sender: TObject);
VAR Action: TDelayAction;
begin
  FDelayTimer.Enabled:= FALSE;
  Action:= FDelayAction;
  FDelayAction:= daNone;
  if NOT FBusy OR FStarting then EXIT;

  case Action of
    daNextStep: nextStep;
    daPoll    : sendPoll;
    daPauseEnd: finishStep;
    daNextCall: sendNextCall;
    daNone    : ;
  end;
end;


procedure TPageDriver.stepTimeOut(Sender: TObject);
VAR Info: string;
begin
  if NOT FStepTimer.Enabled then EXIT;   { a tick can still arrive after the timer was stopped (KillTimer leaves a posted WM_TIMER in the queue): the step has ended }
  FStepTimer.Enabled:= FALSE;
  if NOT FBusy then EXIT;

  if FStarting then
    begin
      Info:= 'The WebView2 browser did not start within ' + IntToStr(BrowserStartTimeOut) + ' ms. ' + BrowserHint;
      doLog('FAILED: ' + StepBrowserStart + ': ' + Info);
      failRun(StepBrowserStart, Info);
      EXIT;
    end;

  if FUaSending then
    begin
      failUserAgent(FUaCall + ' got no answer within ' + IntToStr(UserAgentTimeOut) + ' ms');
      EXIT;
    end;

  Info:= 'timed out after ' + IntToStr(current.TimeOut) + ' ms';
  if FLastSeen <> ''
  then Info:= Info + '. Last seen: ' + FLastSeen;
  failStep(Info);
end;


procedure TPageDriver.nextStep;
begin
  Inc(FIndex);
  if FIndex >= FSteps.Count
  then succeedRun
  else startStep;
end;


procedure TPageDriver.startStep;
VAR Step: TDriverStep;
begin
  Step:= current;
  Inc(FTicket);
  FPhase     := 0;
  FWaitingNav:= FALSE;
  FLastSeen  := '';
  FLastCall  := '';
  FCallMethods.Clear;
  FCallParams.Clear;
  FCallWaits.Clear;
  FStepStart := GetTickCount64;
  doLog(stepLabel + ': start');

  if Step.Kind = skPause then
    begin
      delay(Step.TimeOut, daPauseEnd);
      EXIT;
    end;

  restartTimer(FStepTimer, Step.TimeOut);
  case Step.Kind of
    skNavigate  : startNavigate;
    skWaitFor,
    skWaitGone,
    skWaitUntil,
    skWaitClickable: sendPoll;
    skRunScript : sendScript(Step.Target);
    skReadText  : sendScript(readTextScript(Step.Target));
    skInsertText,
    skTypeText,
    skTypeKeys,
    skFocus     : sendScript(focusScript(Step.Target));
    skClick     : if Step.ClickMode = cmMouse
                  then sendScript(locateScript(Step.Target))
                  else sendScript(scriptClickScript(Step.Target));
    skMovePointer: begin
                    FPressSel:= '';   { a new path: the end of the old one is no longer the pointer's place }
                    sendScript(pointerScript(Step.Target, Step.PointX, Step.PointY));
                  end;
    skPressPointer: startPress;
    skWheel     : begin
                    FPressSel:= '';   { the page moves under the pointer: no PressPointer before a new MovePointer }
                    sendScript(viewportScript);
                  end;
    skPressKey  : begin
                    FPhase:= 1;
                    queueKey(Step.Target);
                    sendNextCall;
                  end;
    skAttachFile: startAttach;
    skDevTools  : begin
                    FPhase:= 1;
                    addCall(Step.Target, Step.Text);
                    sendNextCall;
                  end;
    skRunIsolated: sendIsolatedCall('Page.getFrameTree', '{}');
  end;
end;


procedure TPageDriver.startNavigate;
VAR HR: HResult;
begin
  { Only Run sends the override and the document script, and the WebView that got them is gone (browserCreated).
    No page may see the browser's own identity when the caller asked for another one, so the step fails; the next Run sends them again. }
  if FRemade AND ((UserAgentOverride <> '') OR (DocumentScript <> '')) then
    begin
      failStep('the browser was made again while the queue ran, so the user-agent override or the document script is gone: not navigated');
      EXIT;
    end;

  if NOT hookNavigation then EXIT;

  FPressSel  := '';   { a new page: no PressPointer before a new MovePointer }
  FWaitingNav:= TRUE;
  HR:= FBrowser.DefaultInterface.Navigate(PWideChar(current.Target));
  if Winapi.Windows.Failed(HR)
  then failStep('Navigate refused the address. HRESULT $' + IntToHex(HR, 8));
end;


{ One check of a wait step. The next one is sent only after this one answered (answerArrived), so two checks are never in flight at once. }
procedure TPageDriver.sendPoll;
VAR Step: TDriverStep;
begin
  Step:= current;
  case Step.Kind of
    skWaitFor  : sendScript(waitForScript (Step.Target));
    skWaitGone : sendScript(waitGoneScript(Step.Target));
    skWaitUntil: sendScript(waitUntilScript(Step.Target));
    skWaitClickable: sendScript(clickableScript(Step.Target));
  else
    Assert(FALSE, 'sendPoll: not a wait step');
  end;
end;


{ Trap 1: our own handler for each call. The answer arrives in answerArrived. }
procedure TPageDriver.sendScript(CONST JavaScript: string);
VAR
  Handler: ICoreWebView2ExecuteScriptCompletedHandler;
  HR: HResult;
begin
  if FBrowser.DefaultInterface = NIL then
    begin
      failStep('the browser has no WebView');
      EXIT;
    end;

  Handler:= TAnswerHandler.Create(Self, FTicket);   { held in a variable, never passed as a temporary }
  HR:= FBrowser.DefaultInterface.ExecuteScript(PWideChar(JavaScript), Handler);
  if Winapi.Windows.Failed(HR)
  then failStep('ExecuteScript refused the script. HRESULT $' + IntToHex(HR, 8));
end;


procedure TPageDriver.addCall(CONST Method, Params: string; WaitMs: Integer);
begin
  FCallMethods.Add(Method);
  FCallParams.Add(Params);
  FCallWaits.Add(WaitMs);
end;


{ WaitMs: the pause before the key-down }
procedure TPageDriver.queueKey(CONST Key: string; WaitMs: Integer);
VAR Down, Up: string;
begin
  if NOT keyEvents(Key, Down, Up)
  then raise EArgumentException.Create('TPageDriver: unknown key "' + Key + '"');

  addCall('Input.dispatchKeyEvent', Down, WaitMs);
  addCall('Input.dispatchKeyEvent', Up);
end;


{ Sends the next queued DevTools call, after its wait (TYPE TEXT in the header). With none left, the step is done. }
procedure TPageDriver.sendNextCall;
VAR
  Handler: ICoreWebView2CallDevToolsProtocolMethodCompletedHandler;
  Method, Params: string;
  HR: HResult;
  WaitMs: Integer;
begin
  if FCallMethods.Count = 0 then
    begin
      finishStep;
      EXIT;
    end;

  WaitMs:= FCallWaits[0];
  if WaitMs > 0 then
    begin
      FCallWaits[0]:= 0;   { the timer comes back here, and then the call goes out }
      delay(WaitMs, daNextCall);
      EXIT;
    end;

  Method:= FCallMethods[0];
  Params:= FCallParams[0];
  FCallMethods.Delete(0);
  FCallParams.Delete(0);
  FCallWaits.Delete(0);
  FLastCall:= Method + ' ' + Params;

  if FBrowser.DefaultInterface = NIL then
    begin
      failStep('the browser has no WebView');
      EXIT;
    end;

  Handler:= TAnswerHandler.Create(Self, FTicket);   { held in a variable, never passed as a temporary }
  HR:= FBrowser.DefaultInterface.CallDevToolsProtocolMethod(PWideChar(Method), PWideChar(Params), Handler);
  if Winapi.Windows.Failed(HR)
  then failStep('CallDevToolsProtocolMethod refused ' + FLastCall + '. HRESULT $' + IntToHex(HR, 8));
end;


{ One DevTools call of a RunIsolated step, whose answer isolatedAnswered reads (sendNextCall drops its answers) }
procedure TPageDriver.sendIsolatedCall(CONST Method, Params: string);
VAR
  Handler: ICoreWebView2CallDevToolsProtocolMethodCompletedHandler;
  HR: HResult;
begin
  FLastCall:= Method + ' ' + Copy(Params, 1, 200);

  if FBrowser.DefaultInterface = NIL then
    begin
      failStep('the browser has no WebView');
      EXIT;
    end;

  Handler:= TAnswerHandler.Create(Self, FTicket);   { held in a variable, never passed as a temporary }
  HR:= FBrowser.DefaultInterface.CallDevToolsProtocolMethod(PWideChar(Method), PWideChar(Params), Handler);
  if Winapi.Windows.Failed(HR)
  then failStep('CallDevToolsProtocolMethod refused ' + FLastCall + '. HRESULT $' + IntToHex(HR, 8));
end;


{ ISOLATED WORLD in the header. FPhase 0: Page.getFrameTree answered, 1: Page.createIsolatedWorld answered, 2: Runtime.evaluate answered. }
procedure TPageDriver.isolatedAnswered(CONST Json: string);
VAR
  Value, Inner: TJSONValue;
  FrameId, Text: string;
  ContextId: Integer;
begin
  Value:= TJSONObject.ParseJSONValue(Json);
  TRY
    if NOT (Value is TJSONObject) then
      begin
        failStep('the answer to ' + FLastCall + ' is not a JSON object: ' + Copy(Json, 1, 300));
        EXIT;
      end;

    case FPhase of
      0: begin
           if NOT Value.TryGetValue<string>('frameTree.frame.id', FrameId) OR (FrameId = '') then
             begin
               failStep('Page.getFrameTree gave no frame id: ' + Copy(Json, 1, 300));
               EXIT;
             end;
           FPhase:= 1;
           sendIsolatedCall('Page.createIsolatedWorld', '{"frameId":' + JsString(FrameId) + ',"worldName":' + JsString(IsolatedWorldName) + '}');
         end;

      1: begin
           if NOT Value.TryGetValue<Integer>('executionContextId', ContextId) then
             begin
               failStep('Page.createIsolatedWorld gave no executionContextId: ' + Copy(Json, 1, 300));
               EXIT;
             end;
           FPhase:= 2;
           sendIsolatedCall('Runtime.evaluate', '{"expression":' + JsString(current.Target) + ',"contextId":' + IntToStr(ContextId) + ',"returnByValue":true}');
         end;

      2: begin
           if TJSONObject(Value).GetValue('exceptionDetails') <> NIL then
             begin
               failStep('the script raised in the isolated world: ' + Copy(Json, 1, 400));
               EXIT;
             end;
           Inner:= TJSONObject(Value).FindValue('result.value');
           if Inner = NIL
           then Text:= 'null'            { undefined: as ExecuteScript answers it }
           else
             if Inner is TJSONString
             then Text:= TJSONString(Inner).Value
             else Text:= Inner.ToJSON;
           FResults.AddOrSetValue(current.Name, Text);
           finishStep;
         end;
    else
      Assert(FALSE, 'isolatedAnswered: no such phase');
    end;
  FINALLY
    FreeAndNil(Value);
  END;
end;


{ Every script and DevTools answer of the current step lands here. }
procedure TPageDriver.answerArrived(Ticket: Integer; ErrorCode: HResult; CONST Json: string);
VAR
  Step: TDriverStep;
  Ok, Fatal: Boolean;
  Info: string;
  X, Y: Integer;
begin
  if NOT FBusy OR FStarting OR (Ticket <> FTicket) then EXIT;   { a stale answer: trap 3 }

  if FUaSending then
    begin
      userAgentAnswered(ErrorCode, Json);
      EXIT;
    end;

  Step:= current;

  { A failed script or DevTools call. On a failed DevTools call WebView2 puts the error into Json (the comment above userAgentAnswered). }
  if Winapi.Windows.Failed(ErrorCode) then
    begin
      Info:= 'WebView2 answered with HRESULT $' + IntToHex(ErrorCode, 8);
      if FLastCall <> ''
      then Info:= Info + ' to ' + FLastCall;
      if Json <> ''
      then Info:= Info + '. Answer: ' + Copy(Json, 1, 300);
      failStep(Info);
      EXIT;
    end;

  case Step.Kind of
    skRunScript:
      begin
        FResults.AddOrSetValue(Step.Name, TWebPageReader.UnwrapEnvelope(Json));
        finishStep;
      end;

    skWaitFor,
    skWaitGone,
    skWaitUntil,
    skWaitClickable:
      begin
        readAnswer(Json, Ok, Fatal, Info, X, Y);
        if Ok
        then finishStep
        else
          if Fatal
          then failStep(Info)
          else
            begin
              FLastSeen:= Info;
              delay(PollInterval, daPoll);
            end;
      end;

    skReadText:
      begin
        readAnswer(Json, Ok, Fatal, Info, X, Y);
        if Ok then
          begin
            FResults.AddOrSetValue(Step.Name, Info);
            finishStep;
          end
        else
          failStep(Info);
      end;

    skInsertText:
      if FPhase = 0
      then insertFocused(Json)
      else insertAnswered(Json);

    skTypeText:
      if FPhase = 0
      then typeFocused(Json)
      else sendNextCall;

    skTypeKeys:
      if FPhase = 0
      then typeKeysFocused(Json)
      else sendNextCall;

    skClick:
      if FPhase = 0
      then clickLocated(Json)
      else sendNextCall;

    skMovePointer:
      if FPhase = 0
      then pointerLocated(Json)
      else
        begin
          if FCallMethods.Count = 0
          then pathEnded;   { the last point was answered }
          sendNextCall;
        end;

    skPressPointer:
      if FPhase = 0
      then pressLocated(Json)
      else sendNextCall;

    skWheel:
      if FPhase = 0
      then wheelLocated(Json)
      else sendNextCall;

    skPressKey,
    skDevTools:
      sendNextCall;

    skRunIsolated:
      isolatedAnswered(Json);

    skFocus:
      begin
        readAnswer(Json, Ok, Fatal, Info, X, Y);
        if Ok then
          begin
            doLog(stepLabel + ': ' + Info);
            finishStep;
          end
        else
          failStep(Info);
      end;

    skAttachFile:
      begin
        doLog(stepLabel + ': answer ' + Copy(Json, 1, 300));
        if FPhase = 0
        then attachLocated(Json)
        else sendNextCall;   { DOM.setFileInputFiles answered; no call is left, so the step is done }
      end;
  else
    Assert(FALSE, 'answerArrived: this step sends no request');
  end;
end;


{ The element has the focus and the caret is at its end. Now the text goes in, the way InsertMode says. }
procedure TPageDriver.insertFocused(CONST Json: string);
VAR
  Step: TDriverStep;
  Ok, Fatal: Boolean;
  Info, Part: string;
  X, Y, i: Integer;
  Lines: TStringDynArray;
begin
  readAnswer(Json, Ok, Fatal, Info, X, Y);
  if NOT Ok then
    begin
      failStep(Info);
      EXIT;
    end;

  Step:= current;
  doLog(stepLabel + ': ' + Info);
  FPhase:= 1;
  Lines:= SplitString(ReplaceEnters(Step.Text, #10), #10);   { CR LF, LF and CR all end a line }

  case Step.InsertMode of
    imKeyboard:
      begin
        for i:= 0 to High(Lines) do
          begin
            if i > 0
            then queueKey('Enter');
            if Lines[i] <> ''
            then addCall('Input.insertText', '{"text":' + JsString(Lines[i]) + '}');
          end;
        sendNextCall;
      end;
    imExecCommand: sendScript(execCommandScript(Lines));
    imPaste      : sendScript(pasteScript(ReplaceEnters(Step.Text, #10)));
    imKeyPress   :
      begin
        for Part in keyParts(Step.Text) do
          queueKeyPart(Part, 0, 0);
        sendNextCall;
      end;
  end;
end;


{ TypeText: the element has the focus and the caret is at its end. Each part goes out after its pause. }
procedure TPageDriver.typeFocused(CONST Json: string);
VAR
  Step: TDriverStep;
  Ok, Fatal: Boolean;
  Info: string;
  X, Y, i: Integer;
begin
  readAnswer(Json, Ok, Fatal, Info, X, Y);
  if NOT Ok then
    begin
      failStep(Info);
      EXIT;
    end;

  Step:= current;
  doLog(stepLabel + ': ' + Info);
  FPhase:= 1;
  for i:= 0 to High(Step.Texts) do
    if Step.Texts[i] = #10
    then queueKey('Enter', Step.Pauses[i])
    else
      if Step.Texts[i] <> ''
      then addCall('Input.insertText', '{"text":' + JsString(Step.Texts[i]) + '}', Step.Pauses[i]);
  sendNextCall;
end;


{ TypeKeys: the element has the focus and the caret is at its end. Each part goes out after its gap. }
procedure TPageDriver.typeKeysFocused(CONST Json: string);
VAR
  Step: TDriverStep;
  Ok, Fatal: Boolean;
  Info: string;
  X, Y, i: Integer;
begin
  readAnswer(Json, Ok, Fatal, Info, X, Y);
  if NOT Ok then
    begin
      failStep(Info);
      EXIT;
    end;

  Step:= current;
  doLog(stepLabel + ': ' + Info);
  FPhase:= 1;
  for i:= 0 to High(Step.Texts) do
    queueKeyPart(Step.Texts[i], Step.Pauses[i], Step.Holds[i]);
  sendNextCall;
end;


{ The calls of one part (keyPartCalls): GapMs before the first, HoldMs before the key-up of the character }
procedure TPageDriver.queueKeyPart(CONST Part: string; GapMs, HoldMs: Integer);
VAR
  Methods, Params: TStringDynArray;
  j, HoldAt, Presses, WaitMs: Integer;
begin
  keyPartCalls(Part, Methods, Params, HoldAt, Presses);
  for j:= 0 to High(Methods) do
    begin
      WaitMs:= 0;
      if j = 0      then WaitMs:= GapMs;
      if j = HoldAt then WaitMs:= HoldMs;
      addCall(Methods[j], Params[j], WaitMs);
    end;
end;


{ imKeyboard, imKeyPress: one DevTools call answered. The other two modes: their one script answered.
  The step does not check the text that arrived: the caller reads it back itself (ReadText). }
procedure TPageDriver.insertAnswered(CONST Json: string);
VAR
  Ok, Fatal: Boolean;
  Info: string;
  X, Y: Integer;
begin
  if current.InsertMode IN [imKeyboard, imKeyPress] then
    begin
      sendNextCall;
      EXIT;
    end;

  readAnswer(Json, Ok, Fatal, Info, X, Y);
  if NOT Ok then
    begin
      failStep(Info);
      EXIT;
    end;

  if Info <> ''
  then doLog(stepLabel + ': ' + Info);
  finishStep;
end;


procedure TPageDriver.clickLocated(CONST Json: string);
VAR
  Ok, Fatal: Boolean;
  Info, Point: string;
  X, Y: Integer;
begin
  readAnswer(Json, Ok, Fatal, Info, X, Y);
  if NOT Ok then
    begin
      failStep(Info);
      EXIT;
    end;

  if current.ClickMode = cmScript then
    begin
      finishStep;   { scriptClickScript has clicked already }
      EXIT;
    end;

  doLog(stepLabel + ': ' + Info);
  FPhase:= 1;
  FPointerX:= X;
  FPointerY:= Y;
  FPressSel:= '';   { the pointer left the end of the last path }
  Point:= '"x":' + IntToStr(X) + ',"y":' + IntToStr(Y);
  addCall('Input.dispatchMouseEvent', '{"type":"mouseMoved",'   + Point + '}');
  addCall('Input.dispatchMouseEvent', '{"type":"mousePressed",'  + Point + ',"button":"left","buttons":1,"clickCount":1}');
  addCall('Input.dispatchMouseEvent', '{"type":"mouseReleased",' + Point + ',"button":"left","buttons":0,"clickCount":1}');
  sendNextCall;
end;


{ MovePointer: the target point passed its hit test. The path from the last mouse position goes out, one mouseMoved per point, each after its wait. }
procedure TPageDriver.pointerLocated(CONST Json: string);
VAR
  Step: TDriverStep;
  Ok, Fatal: Boolean;
  Info, Sent: string;
  X, Y, X0, Y0, i, Carry: Integer;
  Points: TArray<TPoint>;
  Last: TPoint;
begin
  readAnswer(Json, Ok, Fatal, Info, X, Y);
  if NOT Ok then
    begin
      failStep(Info);
      EXIT;
    end;

  Step:= current;
  if FPointerX < 0 then
    begin
      X0:= jsonInt(Json, 'w') div 2;   { no mouse event yet: the centre of the viewport }
      Y0:= jsonInt(Json, 'h') div 2;
    end
  else
    begin
      X0:= FPointerX;
      Y0:= FPointerY;
    end;

  FPhase:= 1;
  FPathX:= X;
  FPathY:= Y;
  Points:= pathPoints(X0, Y0, X, Y, Step.Bend, Length(Step.Pauses));
  Last  := Point(X0, Y0);
  Carry := 0;
  Sent  := '';
  for i:= 0 to High(Points) do
    begin
      Inc(Carry, Step.Pauses[i]);
      if Points[i] = Last then CONTINUE;   { the same pixel as the point before: its wait goes to the next point }
      addCall('Input.dispatchMouseEvent', '{"type":"mouseMoved","x":' + IntToStr(Points[i].X) + ',"y":' + IntToStr(Points[i].Y) + ',"button":"none","buttons":0}', Carry);
      Sent := Sent + ' ' + IntToStr(Points[i].X) + ',' + IntToStr(Points[i].Y);
      Last := Points[i];
      Carry:= 0;
    end;
  doLog(stepLabel + ': ' + Info + '; path from ' + IntToStr(X0) + ',' + IntToStr(Y0) + ', bend ' + IntToStr(Step.Bend) + ', ' + IntToStr(FCallMethods.Count) + ' points:' + Sent);

  if FCallMethods.Count = 0
  then pathEnded;   { the pointer is there already }
  sendNextCall;
end;


{ The path is complete: the pointer is at its end, and PressPointer may press there }
procedure TPageDriver.pathEnded;
begin
  FPointerX:= FPathX;
  FPointerY:= FPathY;
  FPressSel:= current.Target;
  FPressX  := FPathX;
  FPressY  := FPathY;
end;


{ PressPointer: only on the point where the last MovePointer to the same selector ended }
procedure TPageDriver.startPress;
begin
  if FPressSel = '' then
    begin
      failStep('no MovePointer ended here since the last page load, mouse click, wheel or press: nothing pressed');
      EXIT;
    end;
  if FPressSel <> current.Target then
    begin
      failStep('the last MovePointer went to ' + FPressSel + ', not to this element: nothing pressed');
      EXIT;
    end;
  sendScript(pressScript(current.Target, FPressX, FPressY));
end;


{ PressPointer: the point is still on the element and the element is enabled. Press, hold, release, with no move between. }
procedure TPageDriver.pressLocated(CONST Json: string);
VAR
  Ok, Fatal: Boolean;
  Info, Where: string;
  X, Y: Integer;
begin
  readAnswer(Json, Ok, Fatal, Info, X, Y);
  if NOT Ok then
    begin
      failStep(Info);
      EXIT;
    end;

  doLog(stepLabel + ': ' + Info);
  FPhase:= 1;
  FPressSel:= '';   { one press per path: a second PressPointer needs a new MovePointer }
  Where:= '"x":' + IntToStr(X) + ',"y":' + IntToStr(Y);
  addCall('Input.dispatchMouseEvent', '{"type":"mousePressed",'  + Where + ',"button":"left","buttons":1,"clickCount":1}');
  addCall('Input.dispatchMouseEvent', '{"type":"mouseReleased",' + Where + ',"button":"left","buttons":0,"clickCount":1}', current.HoldMs);
  sendNextCall;
end;


{ Wheel: the viewport is known. Every event goes to the pointer's place (WHEEL in the header), each after its wait. }
procedure TPageDriver.wheelLocated(CONST Json: string);
VAR
  Step: TDriverStep;
  Ok, Fatal: Boolean;
  Info, Where: string;
  X, Y, W, H, i: Integer;
begin
  readAnswer(Json, Ok, Fatal, Info, X, Y);
  if NOT Ok then
    begin
      failStep(Info);
      EXIT;
    end;

  Step:= current;
  W:= jsonInt(Json, 'w');
  H:= jsonInt(Json, 'h');
  if (W < 1) OR (H < 1) then
    begin
      failStep('the viewport has no size: ' + Info);
      EXIT;
    end;

  if FPointerX < 0 then
    begin
      FPointerX:= W div 2;   { no mouse event yet: the centre of the viewport }
      FPointerY:= H div 2;
    end;
  if FPointerX > W - 1 then FPointerX:= W - 1;
  if FPointerY > H - 1 then FPointerY:= H - 1;

  FPhase:= 1;
  Where:= '"x":' + IntToStr(FPointerX) + ',"y":' + IntToStr(FPointerY);
  for i:= 0 to High(Step.Deltas) do
    addCall('Input.dispatchMouseEvent', '{"type":"mouseWheel",' + Where + ',"deltaX":0,"deltaY":' + IntToStr(Step.Deltas[i]) + ',"modifiers":0,"buttons":0,"pointerType":"mouse"}', Step.Pauses[i]);
  doLog(stepLabel + ': ' + Info + ', wheel at ' + IntToStr(FPointerX) + ',' + IntToStr(FPointerY));
  sendNextCall;
end;


{ AttachFile, call 1 of 2 (ATTACH FILE in the header). A missing file fails the step before any call. }
procedure TPageDriver.startAttach;
VAR Step: TDriverStep;
begin
  Step:= current;
  if NOT FileExists(Step.Text) then
    begin
      failStep('the file does not exist: ' + Step.Text);
      EXIT;
    end;

  addCall('Runtime.evaluate', '{"expression":' + JsString(attachLocateScript(Step.Target)) + ',"returnByValue":false}');
  doLog(stepLabel + ': sending Runtime.evaluate ' + FCallParams[0]);
  sendNextCall;
end;


{ AttachFile, call 2 of 2: the one file input is found; its objectId goes to DOM.setFileInputFiles. }
procedure TPageDriver.attachLocated(CONST Json: string);
VAR ObjectId, Reason: string;
begin
  if NOT readEvaluateAnswer(Json, ObjectId, Reason) then
    begin
      failStep(Reason);
      EXIT;
    end;

  FPhase:= 1;
  addCall('DOM.setFileInputFiles', '{"files":[' + JsString(current.Text) + '],"objectId":' + JsString(ObjectId) + '}');
  doLog(stepLabel + ': sending DOM.setFileInputFiles ' + FCallParams[0]);
  sendNextCall;
end;



{-------------------------------------------------------------------------------------------------------------
   OUTCOME
   failRun and succeedRun fire their event as the very last statement, with Busy already FALSE,
   so the handler may Clear, add steps and Run again.
-------------------------------------------------------------------------------------------------------------}

procedure TPageDriver.finishStep;
begin
  FStepTimer.Enabled:= FALSE;
  Inc(FTicket);
  doLog(stepLabel + ': ok, ' + elapsedMs + ' ms');
  delay(0, daNextStep);   { through the timer, so the next step never starts inside a WebView2 handler }
end;


procedure TPageDriver.failStep(CONST Info: string);
VAR StepName: string;
begin
  StepName:= current.Name;
  doLog(stepLabel + ': FAILED after ' + elapsedMs + ' ms: ' + Info);
  failRun(StepName, Info);
end;


procedure TPageDriver.failRun(CONST StepName, Info: string);
begin
  stopAll;
  if Assigned(OnFailed)
  then OnFailed(Self, StepName, Info);
end;


procedure TPageDriver.succeedRun;
begin
  stopAll;
  doLog('All ' + IntToStr(FSteps.Count) + ' steps done');
  if Assigned(OnDone)
  then OnDone(Self);
end;


procedure TPageDriver.stopAll;
begin
  if FStepTimer  <> NIL then FStepTimer .Enabled:= FALSE;
  if FDelayTimer <> NIL then FDelayTimer.Enabled:= FALSE;
  FDelayAction:= daNone;
  FBusy       := FALSE;
  FStarting   := FALSE;
  FWaitingNav := FALSE;
  FUaSending  := FALSE;
  Inc(FTicket);
end;



{-------------------------------------------------------------------------------------------------------------
   SMALL THINGS
-------------------------------------------------------------------------------------------------------------}

function TPageDriver.current: TDriverStep;
begin
  Assert((FIndex >= 0) AND (FIndex < FSteps.Count), 'TPageDriver: no current step!');
  Result:= TDriverStep(FSteps[FIndex]);
end;


function TPageDriver.stepLabel: string;
begin
  Result:= 'step ' + IntToStr(FIndex + 1) + '/' + IntToStr(FSteps.Count) + ' ' + current.Name;
end;


function TPageDriver.elapsedMs: string;
begin
  Result:= IntToStr(GetTickCount64 - FStepStart);
end;


procedure TPageDriver.doLog(CONST Line: string);
begin
  if Assigned(OnLog)
  then OnLog(Self, Line);
end;


end.
