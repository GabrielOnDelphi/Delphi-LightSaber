UNIT Test.HiddenDesktop;

{=============================================================================================================
   For tests that put a window on screen: they run only when the test EXE runs on a hidden Windows desktop.

   Windows can hold several desktops. The user sees the one named 'Default'.
   UnitTesting\Run-Tests.ps1 starts the test EXEs on another one, so their windows cover nothing and take no keyboard focus.
   When the EXE runs on 'Default', these tests are not registered: DUnitX does not count them, and this unit prints a line that says so.

   How to use it:
     One method:      write [WindowTest] in place of [Test].
     A whole fixture: in the initialization section,
                        if OnHiddenDesktop then TDUnitX.RegisterTestFixture(TMyFixture);

   This unit registers no command line option, because the BioniX test program links it too.
=============================================================================================================}

INTERFACE

USES
  DUnitX.TestFramework,
  DUnitX.Attributes;

TYPE
  { DUnitX searches for TestAttribute with InheritsFrom (TRttiObjectHelper.GetAttributeOfType, DUnitX.Utils.pas),
    and adds no test for a method whose attribute has Enabled = FALSE (DUnitX.FixtureProvider.pas) }
  WindowTestAttribute = class(DUnitX.Attributes.TestAttribute)
  public
    constructor Create;
  end;

function OnHiddenDesktop: Boolean;

IMPLEMENTATION

USES
  Winapi.Windows,
  System.SysUtils;


{ TRUE when the desktop of this thread is not the one the user sees.
  When Windows gives no name, the answer is FALSE: then no window can appear in front of the user. }
function OnHiddenDesktop: Boolean;
VAR
  Name: array[0..255] of Char;
  Needed: DWORD;
begin
  FillChar(Name, SizeOf(Name), 0);
  Result:= GetUserObjectInformation(GetThreadDesktop(GetCurrentThreadId), UOI_NAME, @Name, SizeOf(Name), Needed)
       AND (Name[0] <> #0)
       AND NOT SameText(PChar(@Name), 'Default');
end;


constructor WindowTestAttribute.Create;
begin
  inherited Create(OnHiddenDesktop);
end;


INITIALIZATION
  if IsConsole then
    if OnHiddenDesktop
    then System.Writeln('Window tests: registered (hidden desktop)')
    else System.Writeln('Window tests: NOT registered, they need the hidden desktop. Run UnitTesting\Run-Tests.ps1');

end.
