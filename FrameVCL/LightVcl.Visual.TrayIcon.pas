UNIT LightVcl.Visual.TrayIcon;

{=============================================================================================================
   2026.11.06
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  Features:
       PutIconInTaskbar
       PutIconInSystray

  How to use it:

   procedure TfrmTester.ApplicationEventsMinimize(Sender: TObject);
   begin
     TrayIcon.PutIconInSystray;
   end;

   procedure TfrmTester.TrayIconClick(Sender: TObject);
   begin
     TrayIcon.PutIconInTaskbar;
   end;


  IMPORTANT
    Set Application.ShowMainFormOnTaskbar := False to keep the application's button from appearing on the Windows Taskbar.

   Use balloon like this:
     BalloonTitle := 'Restoring the window.';
     BalloonHint  := 'Click the system tray icon to restore the window.';
     BalloonFlags := bfInfo;

  A window that was maximized before PutIconInSystray comes back maximized. Its normal size and place are kept too.

  FocusFormOnShow (default TRUE): PutIconInTaskbar ends with Application.BringToFront, which calls SetForegroundWindow.
  Set it to FALSE in an AUTOPILOT build, so a test that restores the window does not take the keyboard from the user.
  Same field and same purpose as in TCoolTrayIcon.
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, System.Classes,
  Vcl.Forms, Vcl.ExtCtrls;

TYPE
  TCubicTrayIcon = class(TTrayIcon)
  private
    FWasMaximized: Boolean;                         { The main form was maximized before it went into the tray }
    procedure rememberState;
  public
    FocusFormOnShow: Boolean;
    constructor Create(Owner: TComponent); override;
    procedure PutIconInTaskbar;
    procedure PutIconInSystray;
    procedure PutIconInSystrayBalloon;              { This will also show the balloon IF BalloonHint is not empty. }
  end;

procedure Register;

IMPLEMENTATION


constructor TCubicTrayIcon.Create(Owner: TComponent);
begin
 inherited Create(Owner);
 FocusFormOnShow:= TRUE;
end;


{ Reads the state of the main form while it is on screen.
  A program calls PutIconInSystray from OnMinimize, when the window is already an icon: only Windows knows then that it was maximized.
  Hidden and minimized = it is in the tray already, so the remembered state stays. }
procedure TCubicTrayIcon.rememberState;
VAR
  Form: TForm;
  Placement: TWindowPlacement;
begin
 Form:= Application.MainForm;
 if Form.HandleAllocated AND IsIconic(Form.Handle) then
  begin
   if Form.Visible then
    begin
     Placement.length:= SizeOf(Placement);
     FWasMaximized:= GetWindowPlacement(Form.Handle, @Placement) AND ((Placement.flags AND WPF_RESTORETOMAXIMIZED) <> 0);
    end;
  end
 else
   if Form.WindowState <> wsMinimized
   then FWasMaximized:= Form.WindowState = wsMaximized;
end;


procedure TCubicTrayIcon.PutIconInTaskbar;
VAR WasMinimized: Boolean;
begin
 if Application.MainForm.Visible
 then rememberState;                                 { The program did not use PutIconInSystray, or the window is not in the tray }

 Self.Visible := FALSE;                              { Hide the tray icon and show the window, as it was before it went into the tray }
 Application.MainForm.Show;
 WasMinimized:= Application.MainForm.WindowState = wsMinimized;
 if WasMinimized                                     { A window that is not minimized keeps its state }
 then Application.MainForm.WindowState:= wsNormal;
 ShowWindow(Application.Handle, SW_SHOW);            { This is mandatory with D2007 and up else the main form won't show when Application.MainFormOnTaskBar:= false;                http://delphi.about.com/od/delphitips2008/qt/hide_taskbutton.htm }
 Application.Restore;
 if WasMinimized AND FWasMaximized
 then Application.MainForm.WindowState:= wsMaximized;  { After Application.Restore, which can bring the window to its normal size }
 if FocusFormOnShow
 then Application.BringToFront;
end;



procedure TCubicTrayIcon.PutIconInSystray;
begin
{ ShowWindow(Application.Handle, SW_HIDE); }
 rememberState;
 Application.MainForm.Hide;
 Application.MainForm.WindowState:= wsMinimized;
 Self.Visible:= TRUE;                                { Show the animated tray icon }
end;



procedure TCubicTrayIcon.PutIconInSystrayBalloon;   { This will also show the balloon IF BalloonHint is not empty. }
begin
 PutIconInSystray;
 ShowBalloonHint;
end;










procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TCubicTrayIcon]);
end;


end.
