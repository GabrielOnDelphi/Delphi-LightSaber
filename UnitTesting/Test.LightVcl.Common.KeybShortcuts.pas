unit Test.LightVcl.Common.KeybShortcuts;

{=============================================================================================================
   Unit tests for LightVcl.Common.KeybShortcuts.pas
   Only the routines that take a shortcut apart. RegisterHotShortCut is not tested: it takes a hot key of the whole system.

   Expected values:
     Modifiers for RegisterHotKey: MOD_ALT = 1, MOD_CONTROL = 2, MOD_SHIFT = 4
     https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-registerhotkey
     A TShortCut is the key code + $2000 (Shift), $4000 (Ctrl), $8000 (Alt): scShift, scCtrl, scAlt in System.Classes.pas
=============================================================================================================}

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TTestKeybShortcuts = class
  public
    [Test]
    procedure TestShiftState2Modifier_EachKey;

    [Test]
    procedure TestShiftState2Modifier_IgnoresMouseButtons;

    { 65 = the key A, 112 = the key F1 }
    [Test]
    [TestCase('A',                '65,65,0')]
    [TestCase('Shift+A',          '8257,65,4')]
    [TestCase('Ctrl+A',           '16449,65,2')]
    [TestCase('Alt+F1',           '32880,112,1')]
    [TestCase('Shift+Ctrl+Alt+A', '57409,65,7')]
    [TestCase('No shortcut',      '0,0,0')]
    procedure TestGetShortCutKeyAndModifier(ShortCut, Key, Modifier: Integer);
  end;

implementation

uses
  System.Classes,
  LightVcl.Common.KeybShortcuts;


procedure TTestKeybShortcuts.TestShiftState2Modifier_EachKey;
begin
  Assert.AreEqual(0, Integer(ShiftState2Modifier([])),        'No key');
  Assert.AreEqual(1, Integer(ShiftState2Modifier([ssAlt])),   'Alt');
  Assert.AreEqual(2, Integer(ShiftState2Modifier([ssCtrl])),  'Ctrl');
  Assert.AreEqual(4, Integer(ShiftState2Modifier([ssShift])), 'Shift');
  Assert.AreEqual(7, Integer(ShiftState2Modifier([ssShift, ssCtrl, ssAlt])), 'All three');
end;


procedure TTestKeybShortcuts.TestShiftState2Modifier_IgnoresMouseButtons;
begin
  Assert.AreEqual(2, Integer(ShiftState2Modifier([ssCtrl, ssLeft, ssDouble])));
end;


procedure TTestKeybShortcuts.TestGetShortCutKeyAndModifier(ShortCut, Key, Modifier: Integer);
begin
  Assert.AreEqual(Key,      Integer(GetShortCutKey(TShortCut(ShortCut))),      'Key');
  Assert.AreEqual(Modifier, Integer(GetShortCutModifier(TShortCut(ShortCut))), 'Modifier');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestKeybShortcuts);

end.
