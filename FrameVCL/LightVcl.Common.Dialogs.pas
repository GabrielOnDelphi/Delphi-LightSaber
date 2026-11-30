UNIT LightVcl.Common.Dialogs;

{=============================================================================================================
   2026.11.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Easy message boxes (for VCL only)

   Unattended: when TAppDataCore.Unattended is TRUE, no dialog is shown. A modal MessageBox waits for a
   click, so with nobody at the keyboard - a unit test, a console tool, a Windows service, a scheduled job -
   it blocks for ever. MesajGeneric returns 0, so MesajYesNo returns FALSE (the safe "No").

   Provides simple wrapper functions for displaying message dialogs with appropriate icons.
   All functions use Application.MessageBox internally except MesajTaskDlg which uses TTaskDialog.

   Functions:
     - MesajGeneric    : Base function with customizable icon
     - MessageInfo     : Information message (blue 'i' icon)
     - MessageWarning  : Warning message (yellow triangle icon)
     - MessageError    : Error message (red 'X' icon)
     - MessageErrorLog : Error message AND a line in the log (AppDataCore.LogError with laNever: the log window stays closed)
     - MesajYesNo      : Yes/No question dialog, returns Boolean
     - MesajErrDetail  : Error with "report this bug" text
     - MesajTaskDlg    : Uses modern TTaskDialog (Vista+)

   IMPORTANT:
     Application.MessageBox uses the handle of the current active window.
     This can create problems if the current window (not the main form) is closed.
     The message box will also be closed. So, don't use it in a form created by a thread.

   Blocking Behavior:
     MessageBox is synchronous - it blocks the calling code until dismissed.
     However, it has its own message loop so TTimer events and painting still work.
     Use FormAsyncMessage if you need a non-blocking message box.

   See:
     https://stackoverflow.com/questions/60241794/why-tapplication-messagebox-closes-automatically
     https://stackoverflow.com/questions/15696885/why-does-a-messagebox-not-block-the-application-on-a-synchronized-thread
     https://docs.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-messagebox
=============================================================================================================}

INTERFACE

USES
   System.SysUtils, System.UITypes,
   Vcl.Themes, Vcl.Forms, Vcl.Dialogs;

 { Base message function - Title appears in window caption, Icon uses MB_* constants }
 function  MesajGeneric   (CONST MessageText: string; Title: string= ''; Icon: Integer= -1): Integer;

 { Convenience functions with predefined icons }
 procedure MessageInfo    (CONST MessageText: string; CONST Title: string= '');
 procedure MessageWarning (CONST MessageText: string; CONST Title: string= '');
 procedure MessageError   (CONST MessageText: string; CONST Title: string= '');

 { Same as MessageError, but ALSO writes the error into the log. See the note above the body. }
 procedure MessageErrorLog(CONST MessageText: string; CONST LogText: string= ''; CONST Title: string= '');

 { Extended error dialog with "report this bug" message }
 procedure MesajErrDetail (CONST MessageText, Where: string);

 { Yes/No question dialog - returns True if user clicks Yes }
 function  MesajYesNo     (CONST MessageText: string; CONST Title: string= ''): Boolean;

 { Modern task dialog (Vista+), falls back to MessageInfo on older systems }
 procedure MesajTaskDlg   (CONST MessageText, Title: string);

IMPLEMENTATION

USES
   LightCore, LightCore.AppData, LightCore.LogTypes;

CONST
   { MessageBox constants - defined here to avoid including Windows.pas }
   MB_OK              = $00000000;
   MB_YESNO           = $00000004;
   MB_ICONERROR       = $00000010;
   MB_ICONQUESTION    = $00000020;
   MB_ICONWARNING     = $00000030;
   MB_ICONINFORMATION = $00000040;


{-------------------------------------------------------------------------------------------------------------
   GENERIC MESSAGE
-------------------------------------------------------------------------------------------------------------}

{ Displays a message box with customizable icon.
  MessageText: The message to display (CRLF sequences are normalized)
  Title: Optional caption suffix (prepended with Application.Title)
  Icon: MB_ICON* constant combined with MB_OK or MB_YESNO. Use -1 for default info icon.
  Returns: Dialog result (mrYes, mrNo, mrOk, etc.) or 0 if the message was empty or Unattended is on }
function MesajGeneric(CONST MessageText: string; Title: string = ''; Icon: Integer = -1): Integer;
begin
  if MessageText = ''
  then EXIT(0);

  if TAppDataCore.Unattended
  then EXIT(0);   // See the Unattended note in the unit header. 0 <> mrYes, so MesajYesNo yields FALSE.

  if Icon < 0
  then Icon:= MB_ICONINFORMATION or MB_OK;

  if Title = ''
  then Title:= Application.Title
  else Title:= Application.Title + ' - ' + Title;

  Result:= Application.MessageBox(PChar(CRLFToEnter(MessageText)), PChar(Title), Icon);
end;



{-------------------------------------------------------------------------------------------------------------
   CONVENIENCE FUNCTIONS
   These provide predefined icons for common message types.
-------------------------------------------------------------------------------------------------------------}

{ Information message with blue 'i' icon }
procedure MessageInfo(CONST MessageText: string; CONST Title: string = '');
begin
  MesajGeneric(MessageText, Title, MB_ICONINFORMATION or MB_OK);
end;


{ Warning message with yellow triangle icon.
  If Title is empty, uses 'Warning' as the caption suffix. }
procedure MessageWarning(CONST MessageText: string; CONST Title: string = '');
begin
  if Title = ''
  then MesajGeneric(MessageText, 'Warning', MB_ICONWARNING or MB_OK)
  else MesajGeneric(MessageText, Title, MB_ICONWARNING or MB_OK);
end;


{ Error message with red 'X' icon.
  If Title is empty, uses 'Error' as the caption suffix. }
procedure MessageError(CONST MessageText: string; CONST Title: string = '');
begin
  if Title = ''
  then MesajGeneric(MessageText, 'Error', MB_ICONERROR or MB_OK)
  else MesajGeneric(MessageText, Title, MB_ICONERROR or MB_OK);
end;


{ Shows the error to the user AND writes it into the log.

  Why both: the message box is gone the moment the user clicks OK. The log survives - TRamLog saves
  itself to disk on its own (PeriodicLogSave.logbin, in the AppData folder), so the line is still there
  when the user complains weeks later. Worth logging even a failure that is NOT our fault (read-only
  folder, full disk, dropped network share): it gives context to the next real crash report below it.

  LogText: a short one-line version, for when the dialog text is long and multi-line.
           Left empty, the dialog text itself is logged.

  The line is written with LogError(..., laNever): the message box already tells the user, so the log window
  does not pop up next to it (ShowLogOnError is ignored here). One window per failure, never two.

  TAppDataCore.LogError is safe when AppDataCore is NIL (an application creates it by hand in its DPR,
  and the finalization of LightVcl.Visual.AppData sets it back to NIL during shutdown).

  When Unattended is on, no dialog appears (MesajGeneric returns immediately) but the log line is still written. }
procedure MessageErrorLog(CONST MessageText: string; CONST LogText: string = ''; CONST Title: string = '');
begin
  if LogText = ''
  then TAppDataCore.LogError(MessageText, laNever)
  else TAppDataCore.LogError(LogText, laNever);

  MessageError(MessageText, Title);
end;



{-------------------------------------------------------------------------------------------------------------
   ERROR DETAIL
-------------------------------------------------------------------------------------------------------------}

{ Displays an error message with additional "report this bug" text.
  Where: Location identifier (e.g., function name, module name) shown in caption. }
procedure MesajErrDetail(CONST MessageText, Where: string);
var
  FullMsg: string;
begin
  FullMsg:= MessageText +
            LBRK + 'Please report this error to us and the exact steps to reproduce it and we will fix it.' +
            CRLF + 'Hint: press Control+C to copy this message to clipboard.';

  MesajGeneric(FullMsg, 'Error in ' + Where, MB_ICONERROR or MB_OK);
end;


{-------------------------------------------------------------------------------------------------------------
   YES/NO QUESTION
-------------------------------------------------------------------------------------------------------------}

{ Displays a Yes/No question dialog with question mark icon.
  Returns True if user clicks Yes, False if user clicks No.
  Raises exception if MessageText is empty (prevents accidental empty dialogs).

  Note: Always check for mrYes, not mrNo. If the dialog is closed via X button
  or Alt+F4, the result is neither Yes nor No. See: http://capnbry.net/blog/?p=46 }
function MesajYesNo(CONST MessageText: string; CONST Title: string = ''): Boolean;
begin
  if MessageText = ''
  then RAISE Exception.Create('No message provided for MesajYesNo() !');

  Result:= MesajGeneric(MessageText, Title, MB_ICONQUESTION or MB_YESNO) = mrYes;
end;



{-------------------------------------------------------------------------------------------------------------
   TASK DIALOG (Modern Vista+ Style)

   TTaskDialog provides a modern Windows Vista+ look but has limitations:
   - Doesn't handle long strings well (wraps too early)
   - Width is smaller than MessageBox
   - Use cxWidth property to customize size if needed

   For long messages, prefer MessageInfo/MesajGeneric instead.

   Falls back to MessageInfo on:
   - Windows XP and earlier (Win32MajorVersion < 6)
   - When UseLatestCommonDialogs is False
   - When visual styles are disabled

   See: https://stackoverflow.com/questions/4979556/how-to-use-the-ttaskdialog
-------------------------------------------------------------------------------------------------------------}
procedure MesajTaskDlg(CONST MessageText, Title: string);
var
  DlgTitle: string;
  Dlg: TTaskDialog;
begin
  if MessageText = ''
  then EXIT;

  if TAppDataCore.Unattended
  then EXIT;   // See the Unattended note in the unit header

  { Check if TTaskDialog is available and visual styles are enabled }
  if (Win32MajorVersion >= 6)
  AND UseLatestCommonDialogs
  AND StyleServices.Enabled
  then begin
    Dlg:= TTaskDialog.Create(Application);
    try
      if Title = ''
      then DlgTitle:= Application.Title
      else DlgTitle:= Title;

      Dlg.Caption:= DlgTitle;
      Dlg.Title  := DlgTitle;
      Dlg.Text   := CRLFToEnter(MessageText);
      Dlg.CommonButtons:= [tcbOk];
      Dlg.Execute;
    finally
      FreeAndNil(Dlg);
    end;
  end
  else
    MessageInfo(MessageText, Title);
end;


end.
