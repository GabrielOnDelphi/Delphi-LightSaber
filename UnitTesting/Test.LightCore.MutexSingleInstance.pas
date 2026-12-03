unit Test.LightCore.MutexSingleInstance;

{=============================================================================================================
   Unit tests for LightCore.MutexSingleInstance.pas

   Each test uses a mutex name made of a new GUID, so it can meet no mutex of another program.
   TearDown calls FreeMutex, so no test leaves its mutex open for the next one.
   The whole fixture is compiled only when MSWINDOWS is defined, because IsSingleInstance is declared only on Windows.
=============================================================================================================}

interface

{$IFDEF MSWINDOWS}
uses
  DUnitX.TestFramework,
  System.SysUtils,
  Winapi.Windows,
  LightCore.MutexSingleInstance;

type
  [TestFixture]
  TTestMutexSingleInstance = class
  private
    FName: string;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure Test_EmptyName_RaisesException;

    [Test]
    procedure Test_FirstInstance_ReturnsTrue;

    [Test]
    procedure Test_MutexAlreadyExists_ReturnsFalse;

    [Test]
    procedure Test_CreateMutexFails_ReturnsFalse;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

CONST
  GlobalPrefix = 'Global\';   { IsSingleInstance creates its mutex in the global namespace }


procedure TTestMutexSingleInstance.Setup;
VAR Guid: TGUID;
begin
  CreateGUID(Guid);
  FName:= 'LsTestMutex_' + Copy(GUIDToString(Guid), 2, 36);
end;


procedure TTestMutexSingleInstance.TearDown;
begin
  FreeMutex;
end;


procedure TTestMutexSingleInstance.Test_EmptyName_RaisesException;
begin
  Assert.WillRaise(
    procedure begin IsSingleInstance(''); end,
    Exception,
    'An empty mutex name must raise');
end;


procedure TTestMutexSingleInstance.Test_FirstInstance_ReturnsTrue;
VAR Probe: THandle;
begin
  Assert.IsTrue(IsSingleInstance(FName), 'Nobody holds this mutex yet, so this is the first instance');

  { The mutex must really exist now, held open by the unit }
  Probe:= OpenMutex(SYNCHRONIZE, FALSE, PChar(GlobalPrefix + FName));
  Assert.IsTrue(Probe <> 0, 'The mutex must exist after IsSingleInstance returned TRUE. '+ SysErrorMessage(GetLastError));
  CloseHandle(Probe);
end;


{ Another "instance" (here: the test itself) already holds the mutex }
procedure TTestMutexSingleInstance.Test_MutexAlreadyExists_ReturnsFalse;
VAR Other: THandle;
begin
  Other:= CreateMutex(NIL, FALSE, PChar(GlobalPrefix + FName));
  Assert.IsTrue(Other <> 0, 'Fixture: cannot create the mutex. '+ SysErrorMessage(GetLastError));
  TRY
    Assert.IsFalse(IsSingleInstance(FName), 'The mutex exists, so another instance runs');
  FINALLY
    CloseHandle(Other);
  END;
end;


{ A backslash after the 'Global\' prefix is not allowed in a kernel object name (https://learn.microsoft.com/en-us/windows/win32/api/synchapi/nf-synchapi-createmutexw), so CreateMutex returns 0.
  Without a mutex nothing proves that this is the only instance. }
procedure TTestMutexSingleInstance.Test_CreateMutexFails_ReturnsFalse;
VAR
  BadName: string;
  Probe: THandle;
begin
  BadName:= FName + '\Sub';
  Probe:= CreateMutex(NIL, FALSE, PChar(GlobalPrefix + BadName));
  if Probe <> 0 then CloseHandle(Probe);
  Assert.IsTrue(Probe = 0, 'Fixture: CreateMutex was expected to fail for '+ GlobalPrefix + BadName);

  Assert.IsFalse(IsSingleInstance(BadName), 'IsSingleInstance must not answer TRUE when it could not create the mutex');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestMutexSingleInstance);
{$ENDIF}

end.
