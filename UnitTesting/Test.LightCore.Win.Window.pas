unit Test.LightCore.Win.Window;

{=============================================================================================================
   Unit tests for LightCore.Win.Window.pas
   Tests window finding, visibility, and manipulation functions.

   Note: Many functions interact with the Windows shell and other applications.
   Tests are designed to verify basic functionality without modifying system state.
   Functions that minimize/restore other applications are NOT tested to avoid disruption.
   MinimizeAllExcept is tested through CanMinimizeWnd, the rule it applies to each window, on hidden windows.
=============================================================================================================}

interface
{$IFDEF MSWINDOWS}

uses
  DUnitX.TestFramework,
  System.SysUtils,
  Winapi.Windows,
  System.Classes,
  LightCore.Win.Window;

type
  [TestFixture]
  TTestWindow = class
  private
    FTestWnd: HWND;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { FindTopWindowByClass Tests }
    [Test]
    procedure Test_FindTopWindowByClass_NonExistent_ReturnsZero;

    [Test]
    procedure Test_FindTopWindowByClass_DesktopClass_ReturnsHandle;

    { IsApplicationRunning Tests }
    [Test]
    procedure Test_IsApplicationRunning_EmptyClassName_RaisesException;

    [Test]
    procedure Test_IsApplicationRunning_NonExistentClass_ReturnsFalse;

    [Test]
    procedure Test_IsApplicationRunning_ShellClass_ReturnsTrue;

    { GetTextFromHandle Tests }
    [Test]
    procedure Test_GetTextFromHandle_ZeroHandle_ReturnsEmpty;

    [Test]
    procedure Test_GetTextFromHandle_WindowWithTitle_ReturnsTitle;

    { FindChildWindowByClass Tests }
    [Test]
    procedure Test_FindChildWindowByClass_NonExistent_ReturnsZero;

    { RestoreWindowByName Tests }
    [Test]
    procedure Test_RestoreWindowByName_EmptyClassName_RaisesException;

    [Test]
    procedure Test_RestoreWindowByName_NonExistent_ReturnsFalse;

    { RestoreWindow Tests }
    [Test]
    procedure Test_RestoreWindow_ZeroHandle_RaisesException;

    { SetWindowPos Tests }
    [Test]
    procedure Test_SetWindowPosToFront_ValidHandle_MakesTopmost;

    [Test]
    procedure Test_SetWindowPosToBack_ValidHandle_ClearsTopmost;
  end;


  { MinimizeAllExcept must minimize only the windows that have a taskbar button, and no window of the excepted program.
    The windows of these tests are never shown: CanMinimizeWnd ignores visibility, so nothing appears on screen and nothing is minimized. }
  [TestFixture]
  TTestCanMinimizeWnd = class
  private
    FWindows: array of HWND;
    FOtherProgram: HWND;
    function newWindow(ExStyle: DWORD; Owner: HWND): HWND;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure Test_UnownedNormalWindow_IsMinimized;

    [Test]
    procedure Test_ToolWindow_IsNotMinimized;

    [Test]
    procedure Test_NoActivateWindow_IsNotMinimized;

    [Test]
    procedure Test_OwnedWindow_IsNotMinimized;

    [Test]
    procedure Test_OwnedAppWindow_IsMinimized;

    [Test]
    procedure Test_OtherWindowOfTheExceptedProgram_IsNotMinimized;

    [Test]
    procedure Test_ExceptedWindowItself_IsNotMinimized;

    [Test]
    procedure Test_NoExceptedWindow_NormalWindowIsMinimized;
  end;
{$ENDIF}


implementation
{$IFDEF MSWINDOWS}


procedure TTestWindow.Setup;
begin
  FTestWnd:= AllocateHWnd(NIL);  { Hidden top-level window with the default window procedure }
  if FTestWnd = 0
  then RaiseLastOSError;
  if NOT SetWindowPos(FTestWnd, 0, 0, 0, 100, 100, SWP_NOMOVE OR SWP_NOZORDER OR SWP_NOACTIVATE)   { AllocateHWnd makes it 0x0 }
  then RaiseLastOSError;
end;


function IsTopmost(Wnd: HWND): Boolean;
begin
  Result:= GetWindowLong(Wnd, GWL_EXSTYLE) AND WS_EX_TOPMOST <> 0;
end;


{ Windows does not always let this process make a window topmost. Measured 2026-10-08 on Windows 11 (Tests_LightCore.exe started
  from a terminal): SetWindowPos(HWND_TOPMOST) returns TRUE with GetLastError = 0, yet WS_EX_TOPMOST stays clear. It happened in
  the full run, and in a run of this fixture alone once the test waited 3-5 seconds after the start of the process. A new window,
  20 retries over 1 second, and a visible WS_EX_NOACTIVATE window did not change it. In one full run the call WITH
  SWP_NOACTIVATE worked while the same call WITHOUT it did not.
  So the test first asks Windows with a probe window, straight through the API and with the same flags as the routine under test,
  and skips when Windows refuses.
  The answer can change between two calls, so the test of SetWindowPosToFront asks again when its window did not become topmost. }
function OsAllowsTopmost(Flags: UINT): Boolean;
VAR Probe: HWND;
begin
  Probe:= AllocateHWnd(NIL);
  if Probe = 0
  then RaiseLastOSError;
  TRY
    SetWindowPos(Probe, 0, 0, 0, 100, 100, SWP_NOMOVE OR SWP_NOZORDER OR SWP_NOACTIVATE);
    SetWindowPos(Probe, HWND_TOPMOST, 0, 0, 0, 0, Flags);
    Result:= IsTopmost(Probe);
  FINALLY
    DeallocateHWnd(Probe);
  END;
end;


procedure TTestWindow.TearDown;
begin
  DeallocateHWnd(FTestWnd);
end;


{ FindTopWindowByClass Tests }

procedure TTestWindow.Test_FindTopWindowByClass_NonExistent_ReturnsZero;
VAR
  Handle: THandle;
begin
  Handle:= FindTopWindowByClass('NonExistentWindowClass12345');
  Assert.AreEqual(THandle(0), Handle, 'Non-existent class should return 0');
end;


procedure TTestWindow.Test_FindTopWindowByClass_DesktopClass_ReturnsHandle;
VAR
  Handle: THandle;
begin
  { Progman is the desktop window class, always exists }
  Handle:= FindTopWindowByClass('Progman');
  Assert.IsTrue(Handle <> 0, 'Progman class should exist on Windows');
end;


{ IsApplicationRunning Tests }

procedure TTestWindow.Test_IsApplicationRunning_EmptyClassName_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      IsApplicationRunning('');
    end,
    Exception,
    'Empty class name should raise exception'
  );
end;


procedure TTestWindow.Test_IsApplicationRunning_NonExistentClass_ReturnsFalse;
VAR
  Running: Boolean;
begin
  Running:= IsApplicationRunning('NonExistentWindowClass12345');
  Assert.IsFalse(Running, 'Non-existent class should return False');
end;


procedure TTestWindow.Test_IsApplicationRunning_ShellClass_ReturnsTrue;
VAR
  Running: Boolean;
begin
  { Shell_TrayWnd is the taskbar, always exists on Windows }
  Running:= IsApplicationRunning('Shell_TrayWnd');
  Assert.IsTrue(Running, 'Shell_TrayWnd should always exist');
end;


{ GetTextFromHandle Tests }

procedure TTestWindow.Test_GetTextFromHandle_ZeroHandle_ReturnsEmpty;
VAR
  Text: string;
begin
  Text:= GetTextFromHandle(0);
  Assert.AreEqual('', Text, 'Zero handle should return empty string');
end;


procedure TTestWindow.Test_GetTextFromHandle_WindowWithTitle_ReturnsTitle;
CONST
  Title = 'LightSaber test window';
begin
  if NOT SetWindowText(FTestWnd, Title)
  then RaiseLastOSError;

  Assert.AreEqual(Title, GetTextFromHandle(FTestWnd), 'GetTextFromHandle must return the whole window title');
end;


{ FindChildWindowByClass Tests }

procedure TTestWindow.Test_FindChildWindowByClass_NonExistent_ReturnsZero;
VAR
  Handle: THandle;
begin
  Handle:= FindChildWindowByClass(GetDesktopWindow, 'NonExistentClass12345');
  Assert.AreEqual(THandle(0), Handle, 'Non-existent child class should return 0');
end;


{ RestoreWindowByName Tests }

procedure TTestWindow.Test_RestoreWindowByName_EmptyClassName_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      RestoreWindowByName('');
    end,
    Exception,
    'Empty class name should raise exception'
  );
end;


procedure TTestWindow.Test_RestoreWindowByName_NonExistent_ReturnsFalse;
VAR
  Found: Boolean;
begin
  Found:= RestoreWindowByName('NonExistentWindowClass12345');
  Assert.IsFalse(Found, 'Non-existent window class should return False');
end;


{ RestoreWindow Tests }

procedure TTestWindow.Test_RestoreWindow_ZeroHandle_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      RestoreWindow(0);
    end,
    Exception,
    'Zero handle should raise exception'
  );
end;


{ SetWindowPos Tests }

{ Ends the test as passed, although it checked nothing. The runner is in quiet mode and the XML file holds no message of a passed test,
  so this line in the console output is the only sign of the skip. }
procedure passAsSkipped(CONST TestName, Reason: string);
begin
  if IsConsole
  then Writeln('SKIPPED ', TestName, ': ', Reason);
  Assert.Pass(Reason);
end;


{ The window under test is created AFTER the probe, not taken from Setup. Measured in the full Tests_LightCore run:
  the window that Setup created stayed refused (SetWindowPos TRUE, GetLastError 0, WS_EX_TOPMOST clear, also without
  SWP_NOACTIVATE), while a window created after the probe became topmost through SetWindowPosToFront every time.
  The run that shows it: Test.LightCore.Pascal .. Test.LightCore.Win.WinVersionApi without the two Test.LightCore.System fixtures.
  When the window is not topmost after SetWindowPosToFront, a second probe decides: refused = Windows refuses now, the test skips;
  allowed = SetWindowPosToFront is broken, the test fails. }
procedure TTestWindow.Test_SetWindowPosToFront_ValidHandle_MakesTopmost;
CONST
  Flags = SWP_NOMOVE OR SWP_NOSIZE OR SWP_NOACTIVATE;   { The flags SetWindowPosToFront passes }
VAR Wnd: HWND;
begin
  if NOT OsAllowsTopmost(Flags)
  then passAsSkipped('Test_SetWindowPosToFront_ValidHandle_MakesTopmost', 'Windows refuses to make a window of this process topmost right now (see OsAllowsTopmost)');

  Wnd:= AllocateHWnd(NIL);
  if Wnd = 0
  then RaiseLastOSError;
  TRY
    if NOT SetWindowPos(Wnd, 0, 0, 0, 100, 100, SWP_NOMOVE OR SWP_NOZORDER OR SWP_NOACTIVATE)
    then RaiseLastOSError;
    Assert.IsFalse(IsTopmost(Wnd), 'Precondition: the test window starts not topmost');

    SetWindowPosToFront(Wnd);

    if NOT IsTopmost(Wnd)
    AND NOT OsAllowsTopmost(Flags)
    then passAsSkipped('Test_SetWindowPosToFront_ValidHandle_MakesTopmost', 'Windows refuses to make a window of this process topmost since the first probe (see OsAllowsTopmost)');

    Assert.IsTrue(IsTopmost(Wnd), 'SetWindowPosToFront must make the window topmost. ExStyle=' + IntToHex(GetWindowLong(Wnd, GWL_EXSTYLE), 8));
  FINALLY
    DeallocateHWnd(Wnd);
  END;
end;


{ The window is created after the probe, for the reason given above Test_SetWindowPosToFront_ValidHandle_MakesTopmost }
procedure TTestWindow.Test_SetWindowPosToBack_ValidHandle_ClearsTopmost;
CONST
  Flags = SWP_NOMOVE OR SWP_NOSIZE OR SWP_NOACTIVATE;
VAR Wnd: HWND;
begin
  if NOT OsAllowsTopmost(Flags)
  then passAsSkipped('Test_SetWindowPosToBack_ValidHandle_ClearsTopmost', 'Windows refuses to make a window of this process topmost right now (see OsAllowsTopmost)');

  Wnd:= AllocateHWnd(NIL);
  if Wnd = 0
  then RaiseLastOSError;
  TRY
    if NOT SetWindowPos(Wnd, 0, 0, 0, 100, 100, SWP_NOMOVE OR SWP_NOZORDER OR SWP_NOACTIVATE)
    then RaiseLastOSError;
    if NOT SetWindowPos(Wnd, HWND_TOPMOST, 0, 0, 0, 0, Flags)
    then RaiseLastOSError;
    if NOT IsTopmost(Wnd)
    then passAsSkipped('Test_SetWindowPosToBack_ValidHandle_ClearsTopmost', 'Windows did not make the test window topmost, although it allowed the probe window (see OsAllowsTopmost)');

    SetWindowPosToBack(Wnd);

    Assert.IsFalse(IsTopmost(Wnd), 'SetWindowPosToBack must clear the topmost flag');
  FINALLY
    DeallocateHWnd(Wnd);
  END;
end;




{ TTestCanMinimizeWnd }

procedure TTestCanMinimizeWnd.Setup;
begin
  FWindows:= NIL;
  FOtherProgram:= FindWindow('Shell_TrayWnd', NIL);   { The taskbar: a window of another process (explorer.exe) }
  Assert.IsTrue(FOtherProgram <> 0, 'Precondition: the taskbar window Shell_TrayWnd must exist');
end;


procedure TTestCanMinimizeWnd.TearDown;
begin
  { Owned windows first: DestroyWindow of an owner also destroys the windows it owns }
  for VAR i:= High(FWindows) downto 0 DO
    if IsWindow(FWindows[i])
    then DestroyWindow(FWindows[i]);
  FWindows:= NIL;
end;


{ A hidden top-level window of this process. WS_POPUP plus an Owner makes an owned window. }
function TTestCanMinimizeWnd.newWindow(ExStyle: DWORD; Owner: HWND): HWND;
begin
  Result:= CreateWindowEx(ExStyle, 'STATIC', 'LightSaber CanMinimizeWnd test', WS_POPUP, 0, 0, 10, 10, Owner, 0, HInstance, NIL);
  if Result = 0
  then RaiseLastOSError;
  FWindows:= FWindows + [Result];
  Assert.IsFalse(IsWindowVisible(Result), 'Precondition: the test window must stay hidden');
end;


procedure TTestCanMinimizeWnd.Test_UnownedNormalWindow_IsMinimized;
begin
  Assert.IsTrue(CanMinimizeWnd(newWindow(0, 0), FOtherProgram), 'An unowned window that is no tool window has a taskbar button, so it must be minimized');
end;


procedure TTestCanMinimizeWnd.Test_ToolWindow_IsNotMinimized;
begin
  Assert.IsFalse(CanMinimizeWnd(newWindow(WS_EX_TOOLWINDOW, 0), FOtherProgram), 'A tool window has no taskbar button: minimized, it would stay on screen as a small title bar');
end;


procedure TTestCanMinimizeWnd.Test_NoActivateWindow_IsNotMinimized;
begin
  Assert.IsFalse(CanMinimizeWnd(newWindow(WS_EX_NOACTIVATE, 0), FOtherProgram), 'A WS_EX_NOACTIVATE window has no taskbar button: minimized, it would stay on screen as a small title bar');
end;


procedure TTestCanMinimizeWnd.Test_OwnedWindow_IsNotMinimized;
VAR Owner: HWND;
begin
  Owner:= newWindow(0, 0);
  Assert.IsFalse(CanMinimizeWnd(newWindow(0, Owner), FOtherProgram), 'An owned window has no taskbar button; Windows hides it with its owner');
end;


procedure TTestCanMinimizeWnd.Test_OwnedAppWindow_IsMinimized;
VAR Owner: HWND;
begin
  Owner:= newWindow(0, 0);
  Assert.IsTrue(CanMinimizeWnd(newWindow(WS_EX_APPWINDOW, Owner), FOtherProgram), 'WS_EX_APPWINDOW forces a taskbar button, so the window must be minimized');
end;


{ The case of BioniX: Application.MainFormOnTaskbar = FALSE, so the TApplication window (unowned, with the taskbar button) owns the main form.
  Minimizing the TApplication window hides the whole program. }
procedure TTestCanMinimizeWnd.Test_OtherWindowOfTheExceptedProgram_IsNotMinimized;
VAR MainWnd, AppWnd: HWND;
begin
  MainWnd:= newWindow(0, 0);
  AppWnd := newWindow(0, 0);
  Assert.IsFalse(CanMinimizeWnd(AppWnd, MainWnd), 'A window of the same process as the excepted window must not be minimized');
end;


procedure TTestCanMinimizeWnd.Test_ExceptedWindowItself_IsNotMinimized;
VAR Wnd: HWND;
begin
  Wnd:= newWindow(0, 0);
  Assert.IsFalse(CanMinimizeWnd(Wnd, Wnd), 'The excepted window must not be minimized');
end;


procedure TTestCanMinimizeWnd.Test_NoExceptedWindow_NormalWindowIsMinimized;
begin
  Assert.IsTrue(CanMinimizeWnd(newWindow(0, 0), 0), 'With no excepted window, a window with a taskbar button must be minimized');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestWindow);
  TDUnitX.RegisterTestFixture(TTestCanMinimizeWnd);
{$ENDIF}

end.
