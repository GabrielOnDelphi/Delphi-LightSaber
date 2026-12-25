unit Test.LightVcl.Common.SystemSecurity;

{=============================================================================================================
   Unit tests for LightVcl.Common.SystemSecurity.pas
   Only CalculatePasswordStrength: the other routine of the unit changes a setting of Windows.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  LightVcl.Common.SystemSecurity;

type
  [TestFixture]
  TTestSystemSecurity = class
  public
    { One point each: 8 characters or more, a lowercase letter, an uppercase letter, a digit, a special character }
    [Test]
    [TestCase('Empty',            ',0')]
    [TestCase('Lowercase only',   'abc,1')]
    [TestCase('Uppercase only',   'ABC,1')]
    [TestCase('Digits only',      '123,1')]
    [TestCase('Seven letters',    'abcdefg,1')]
    [TestCase('Long lowercase',   'abcdefgh,2')]
    [TestCase('All five',         'Abcdef1!,5')]
    [TestCase('No special',       'Abcdefg1,4')]
    procedure Test_Strength(CONST Password: string; Expected: Integer);

    { The password holds only this character, so the special character is the only point }
    [Test]
    [TestCase('Exclamation', '33')]
    [TestCase('Space',       '32')]
    [TestCase('Quote',       '34')]
    [TestCase('Comma',       '44')]
    [TestCase('Minus',       '45')]
    [TestCase('Dot',         '46')]
    [TestCase('Slash',       '47')]
    [TestCase('Colon',       '58')]
    [TestCase('Equals',      '61')]
    [TestCase('Question',    '63')]
    [TestCase('Backslash',   '92')]
    [TestCase('Underscore',  '95')]
    [TestCase('Tilde',       '126')]
    [TestCase('Euro',        '8364')]
    procedure Test_SpecialCharacter_Counts(CharCode: Integer);

    { An accented letter is a letter, not a special character }
    [Test]
    procedure Test_AccentedLetter_IsNotSpecial;
  end;


implementation


procedure TTestSystemSecurity.Test_Strength(CONST Password: string; Expected: Integer);
begin
  Assert.AreEqual(Expected, CalculatePasswordStrength(Password), 'Password: ' + Password);
end;


procedure TTestSystemSecurity.Test_SpecialCharacter_Counts(CharCode: Integer);
begin
  Assert.AreEqual(1, CalculatePasswordStrength(Char(CharCode)), 'Character: ' + Char(CharCode));
end;


procedure TTestSystemSecurity.Test_AccentedLetter_IsNotSpecial;
begin
  Assert.AreEqual(1, CalculatePasswordStrength(#$00E9), 'e with acute: one point, for the lowercase letter');
  Assert.AreEqual(0, CalculatePasswordStrength(#$4F60), 'A Chinese letter has no case, and it is not a special character');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestSystemSecurity);

end.
