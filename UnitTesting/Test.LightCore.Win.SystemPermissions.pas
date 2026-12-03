unit Test.LightCore.Win.SystemPermissions;

{=============================================================================================================
   Unit tests for LightCore.Win.SystemPermissions.pas
   Tests system permission and privilege utility functions.

   IMPORTANT: Only read-only/query functions are tested.
   Functions that would actually modify privileges are tested minimally for safety.

   The whole fixture is compiled only when MSWINDOWS is defined, because LightCore.Win.SystemPermissions is Windows-only.
   The tests of AppHasAdminRights, IsUserAdmin and CurrentUserHasAdminRights are in Test.LightCore.SystemPermissions.pas.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

{$IFDEF MSWINDOWS}
uses
  DUnitX.TestFramework,
  System.SysUtils;

type
  [TestFixture]
  TTestWinSystemPermissions = class
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { AppElevationLevel Tests - Read-only, safe to call }
    [Test]
    procedure TestAppElevationLevel_ReturnsValidValue;

    [Test]
    procedure TestAppElevationLevel_InExpectedRange;

    { SetPrivilege Tests - Minimal testing, don't actually change privileges }
    [Test]
    procedure TestSetPrivilege_EmptyName_RaisesException;

    [Test]
    procedure TestSetPrivilege_InvalidPrivilege_ReturnsFalse;

    { Neither test changes the token: one asks for a privilege the token does not hold, the other enables one that is already enabled }
    [Test]
    procedure TestSetPrivilege_PrivilegeNotHeld_ReturnsFalse;

    [Test]
    procedure TestSetPrivilege_EnabledPrivilege_ReturnsTrue;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses
  Winapi.Windows,
  LightCore.Win.SystemPermissions;


{ Looks up a privilege in the token of this process, independently of SetPrivilege.
  Returns FALSE when the token does not hold it; else TRUE, with the privilege's attributes (SE_PRIVILEGE_ENABLED and others). }
function tokenPrivilege(CONST Name: string; out Attributes: DWORD): Boolean;
VAR
  Token: THandle;
  Luid: TLargeInteger;
  Size: DWORD;
  Buffer: TBytes;
  Privileges: PTokenPrivileges;
  Entry: PLUIDAndAttributes;
begin
  Result:= FALSE;
  Attributes:= 0;
  Assert.IsTrue(LookupPrivilegeValue(NIL, PChar(Name), Luid), 'Unknown privilege name: '+ Name);
  Assert.IsTrue(OpenProcessToken(GetCurrentProcess, TOKEN_QUERY, Token), 'OpenProcessToken failed');
  TRY
    Size:= 0;
    GetTokenInformation(Token, TokenPrivileges, NIL, 0, Size);   { Fails on purpose: it only returns the size needed }
    Assert.IsTrue(Size > 0, 'GetTokenInformation returned no size');
    SetLength(Buffer, Size);
    Assert.IsTrue(GetTokenInformation(Token, TokenPrivileges, @Buffer[0], Size, Size), 'GetTokenInformation failed');

    Privileges:= PTokenPrivileges(@Buffer[0]);
    { The array is declared with one element, so walk it by address to stay clear of the range check }
    Entry:= @Privileges.Privileges[0];
    for VAR i:= 1 to Integer(Privileges.PrivilegeCount) do
     begin
       if Entry.Luid = Luid then
        begin
          Attributes:= Entry.Attributes;
          EXIT(TRUE);
        end;
       Inc(Entry);
     end;
  FINALLY
    CloseHandle(Token);
  END;
end;


procedure TTestWinSystemPermissions.Setup;
begin
  // No setup needed for read-only tests
end;


procedure TTestWinSystemPermissions.TearDown;
begin
  // No cleanup needed
end;


{ AppElevationLevel Tests }

procedure TTestWinSystemPermissions.TestAppElevationLevel_ReturnsValidValue;
var
  Level: Integer;
begin
  Level:= AppElevationLevel;
  // Should return -1 (error) or 1-3 (valid elevation types)
  Assert.IsTrue((Level = -1) OR ((Level >= 1) AND (Level <= 3)),
    'AppElevationLevel should return -1 (error) or 1-3 (valid elevation type)');
end;


procedure TTestWinSystemPermissions.TestAppElevationLevel_InExpectedRange;
var
  Level: Integer;
begin
  Level:= AppElevationLevel;
  // On modern Windows with UAC, should typically return 1, 2, or 3
  // -1 indicates an error (e.g., insufficient permissions to query)
  Assert.IsTrue(Level >= -1, 'AppElevationLevel should not return values below -1');
  Assert.IsTrue(Level <= 3, 'AppElevationLevel should not return values above 3');
end;


{ SetPrivilege Tests }

procedure TTestWinSystemPermissions.TestSetPrivilege_EmptyName_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      SetPrivilege('', TRUE);
    end,
    Exception,
    'SetPrivilege should raise exception for empty privilege name'
  );
end;


procedure TTestWinSystemPermissions.TestSetPrivilege_InvalidPrivilege_ReturnsFalse;
var
  Result: Boolean;
begin
  // An invalid privilege name should return FALSE (not raise exception)
  Result:= SetPrivilege('NonExistentPrivilege12345', TRUE);
  Assert.IsFalse(Result, 'SetPrivilege should return FALSE for invalid privilege names');
end;


{ AdjustTokenPrivileges succeeds with ERROR_NOT_ALL_ASSIGNED for a privilege the token does not hold (https://learn.microsoft.com/en-us/windows/win32/api/securitybaseapi/nf-securitybaseapi-adjusttokenprivileges).
  SeTcbPrivilege ("Act as part of the operating system") is the privilege asked for. }
procedure TTestWinSystemPermissions.TestSetPrivilege_PrivilegeNotHeld_ReturnsFalse;
CONST
  NotHeld = 'SeTcbPrivilege';
VAR
  Attributes: DWORD;
begin
  if tokenPrivilege(NotHeld, Attributes) then
   begin
     Assert.Pass('The token of this process holds '+ NotHeld +', so a refused privilege cannot be tested here');
     EXIT;
   end;

  Assert.IsFalse(SetPrivilege(NotHeld, TRUE), 'SetPrivilege must return FALSE when the token does not hold the privilege');
  Assert.IsFalse(tokenPrivilege(NotHeld, Attributes), 'The token must still not hold '+ NotHeld);
end;


{ SeChangeNotifyPrivilege is held and enabled in a normal user token: enabling it again changes nothing and must succeed }
procedure TTestWinSystemPermissions.TestSetPrivilege_EnabledPrivilege_ReturnsTrue;
CONST
  Enabled = 'SeChangeNotifyPrivilege';
VAR
  Attributes: DWORD;
begin
  Assert.IsTrue(tokenPrivilege(Enabled, Attributes), 'Fixture: the token does not hold '+ Enabled);
  Assert.IsTrue(Attributes AND SE_PRIVILEGE_ENABLED <> 0, 'Fixture: '+ Enabled +' is not enabled');

  Assert.IsTrue(SetPrivilege(Enabled, TRUE), 'SetPrivilege must return TRUE for a privilege the token holds');
  Assert.IsTrue(tokenPrivilege(Enabled, Attributes), 'The token must still hold '+ Enabled);
  Assert.IsTrue(Attributes AND SE_PRIVILEGE_ENABLED <> 0, Enabled +' must stay enabled');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestWinSystemPermissions);
{$ENDIF}

end.
