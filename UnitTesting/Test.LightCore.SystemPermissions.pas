unit Test.LightCore.SystemPermissions;

{=============================================================================================================
   Unit tests for LightCore.SystemPermissions.pas
   Tests system permission and privilege utility functions.

   IMPORTANT: Only read-only/query functions are tested.

   The expected answer comes from a second source of the same fact: IsUserAnAdmin of shell32.dll, which tests
   whether the current user is a member of the Administrators group
   (https://learn.microsoft.com/en-us/windows/win32/api/shlobj_core/nf-shlobj_core-isuseranadmin).
   It is Windows' own code, not the CheckTokenMembership call of LightCore.SystemPermissions, so a wrong SID,
   a wrong token or an inverted result there makes the tests fail, in an elevated and in a normal process alike.

   The whole fixture is compiled only when MSWINDOWS is defined, because off Windows LightCore.SystemPermissions declares nothing.
   The tests of AppElevationLevel and SetPrivilege are in Test.LightCore.Win.SystemPermissions.pas.
=============================================================================================================}

interface

{$IFDEF MSWINDOWS}
uses
  DUnitX.TestFramework,
  System.SysUtils;

type
  [TestFixture]
  TTestSystemPermissions = class
  public
    [Test]
    procedure TestAppHasAdminRights_MatchesShell;

    [Test]
    procedure TestIsUserAdmin_MatchesShell;

    [Test]
    procedure TestCurrentUserHasAdminRights_MatchesShell;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}
uses
  Winapi.ShlObj,
  LightCore.SystemPermissions;


function ShellSaysAdmin: Boolean;
begin
  Result:= Winapi.ShlObj.IsUserAnAdmin;
end;


{ Called twice: the first call in the process loads CheckTokenMembership from advapi32.dll, every later one uses the stored pointer. When this fixture runs alone, both paths are checked. }
procedure TTestSystemPermissions.TestAppHasAdminRights_MatchesShell;
begin
  Assert.AreEqual(ShellSaysAdmin, AppHasAdminRights, 'AppHasAdminRights (first call) must match IsUserAnAdmin');
  Assert.AreEqual(ShellSaysAdmin, AppHasAdminRights, 'AppHasAdminRights (second call) must match IsUserAnAdmin');
end;


procedure TTestSystemPermissions.TestIsUserAdmin_MatchesShell;
begin
  Assert.AreEqual(ShellSaysAdmin, IsUserAdmin, 'IsUserAdmin must match IsUserAnAdmin');
end;


procedure TTestSystemPermissions.TestCurrentUserHasAdminRights_MatchesShell;
begin
  Assert.AreEqual(ShellSaysAdmin, CurrentUserHasAdminRights, 'CurrentUserHasAdminRights must match IsUserAnAdmin');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestSystemPermissions);
{$ENDIF}

end.
