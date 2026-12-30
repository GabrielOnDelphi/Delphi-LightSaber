UNIT FormUniversalEula;

{=============================================================================================================
   2026.12.30
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   UNIVERSAL EULA FORM

   Displays the End User License Agreement (EULA) in a modal dialog.
   The license text can be loaded from an external file or uses the built-in default text.

   USAGE:
     Call TfrmEULA.ShowAsModal to display the EULA dialog.
     The form stays on top and must be acknowledged before continuing.

     Call TfrmEULA.AskToAccept when the user must agree before he may use the program.
     The form then has two buttons: 'I accept', and one that says no. Escape, Alt+F4 and Enter do not accept.
     AskToAccept returns FALSE when the user did not accept: the caller ends the program.
     The answer stands in the INI file. MustAskAgain tells at the next start that an earlier question got no yes.

     Call TfrmEULA.AskToAccept(TRUE) to save also which text was accepted: its checksum, not a version number,
     because a checksum cannot be forgotten when somebody edits the text.
     At each later start, when TextHasChanged is TRUE, call AskToAccept(TRUE) again.

   EXTERNAL EULA FILE:
     Place 'Eula.txt' in AppData.AppSysDir to override the built-in license text.

   NOTES:
     - After ShowAsModal the form closes on OK button, Enter key, or Escape key
     - DON'T ADD IT TO ANY DPK!

   See: Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
=============================================================================================================}

INTERFACE
{$DENYPACKAGEUNIT ON}

USES
  Winapi.Windows, System.SysUtils, System.Classes, Vcl.Controls, Vcl.Forms, LightVcl.Visual.AppDataForm, Vcl.StdCtrls;

TYPE
  TfrmEULA = class(TLightForm)
    btnOK: TButton;
    btnDecline: TButton;          { Visible only after SetAcceptMode }
    mmoLicense: TMemo;
    procedure btnOKClick(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure btnDeclineClick(Sender: TObject);
  private
    FAcceptMode: Boolean;
    FAccepted: Boolean;
    FLicenseText: string;
    class function  wasAccepted(IfNeverAsked: Boolean): Boolean;
    class function  tryCurrentText(OUT Text: string): Boolean;
  public
    procedure SetAcceptMode;
    property Accepted: Boolean read FAccepted;      { TRUE only after a click on 'I accept' in the accept mode }
    class procedure ShowAsModal;
    class function  AskToAccept(RememberText: Boolean= FALSE): Boolean;
    class function  MustAskAgain: Boolean;
    class procedure SaveAnswer(IsAccepted: Boolean);

    { Which text was accepted. Only for a program that calls AskToAccept(TRUE) }
    class function  TextHasChanged: Boolean;
    class function  IsOtherText(CONST Text: string): Boolean;
    class function  TextMark(CONST Text: string): string;
    class procedure SaveMark(CONST Text: string);
    class procedure SaveNoBeforeQuestion(RememberText: Boolean);
  end;


IMPLEMENTATION {$R *.dfm}

USES
   System.Hash, LightCore.TextFile, LightCore.AppData, LightCore.IniFile, LightVcl.Visual.AppData, LightVcl.Common.CenterControl;

CONST
  EULA_FILENAME = 'Eula.txt';
  INI_SECTION   = 'License agreement';
  INI_ACCEPTED  = 'Accepted';
  INI_MARK      = 'AcceptedText';      { TextMark of the accepted text }


{ Displays the EULA form as a modal dialog.
  If an external Eula.txt file exists in AppSysDir, it loads that text.
  Otherwise uses the built-in license text from the form. }
class procedure TfrmEULA.ShowAsModal;
begin
  AppData.CreateFormModalCentered(TfrmEULA);
end;


{ Shows the agreement and waits for a yes or a no. Returns TRUE when the user clicked 'I accept'.
  The 'no' is saved before the form is shown, so a program that is killed meanwhile asks again at its next start.
  Unattended: nobody can answer. Nothing is shown or saved, and the program may go on.
  RememberText: a yes also saves the mark of the text on screen, for TextHasChanged. }
class function TfrmEULA.AskToAccept(RememberText: Boolean= FALSE): Boolean;
VAR Form: TfrmEULA;
begin
  if AppData.Unattended then EXIT(TRUE);

  SaveNoBeforeQuestion(RememberText);
  AppData.CreateForm(TfrmEULA, Form, FALSE, asNone);
  Form.SetAcceptMode;
  CenterFormOnMainFormMonitor(Form);
  Form.ShowModal;
  Result:= Form.Accepted;        { The form still exists: caFree only posts the message that frees it }
  if Result then
   begin
    if RememberText
    then SaveMark(Form.FLicenseText);      { Before the yes: a yes without a mark would ask again }
    SaveAnswer(TRUE);
   end;
end;


{ Saves the 'no' that stands until the user clicks 'I accept'.
  Not when a user who accepted an older text is asked again: the old mark already makes the next start ask,
  and a 'no' would make MustAskAgain take him for a user who never accepted anything. }
class procedure TfrmEULA.SaveNoBeforeQuestion(RememberText: Boolean);
begin
  if NOT (RememberText AND wasAccepted(FALSE))
  then SaveAnswer(FALSE);
end;


{ TRUE when the user accepted another text than the one that AskToAccept would show now, or when nobody knows which one he accepted.
  FALSE when he accepted none: that is the question of MustAskAgain.
  Shows nothing. A text that cannot be read is logged and gives FALSE: there is nothing to accept. }
class function TfrmEULA.TextHasChanged: Boolean;
VAR Text: string;
begin
  Result:= wasAccepted(FALSE)
       AND tryCurrentText(Text)
       AND IsOtherText(Text);
end;


{ No mark in the INI file also counts as another text }
class function TfrmEULA.IsOtherText(CONST Text: string): Boolean;
VAR Ini: TIniFileEx;
begin
  Ini:= TIniFileEx.Create(INI_SECTION, TAppDataCore.IniFile);
  TRY
    Result:= NOT SameText(Ini.Read(INI_MARK, ''), TextMark(Text));
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ SHA-256 of the words, with one space between them.
  A line end, an indent, an empty line, a wrapped line or a byte order mark does not change it. }
class function TfrmEULA.TextMark(CONST Text: string): string;
CONST BYTE_ORDER_MARK = #$FEFF;
VAR
  Words: TStringBuilder;
  C: Char;
  Gap: Boolean;
begin
  Words:= TStringBuilder.Create;
  TRY
    Gap:= FALSE;
    for C in Text do
      if (C <= ' ') OR (C = BYTE_ORDER_MARK)
      then Gap:= TRUE
      else
        begin
          if Gap AND (Words.Length > 0)
          then Words.Append(' ');
          Words.Append(C);
          Gap:= FALSE;
        end;
    Result:= THashSHA2.GetHashString(Words.ToString);      { Hashes the UTF-8 bytes, so the code page of the PC does not matter }
  FINALLY
    FreeAndNil(Words);
  END;
end;


class procedure TfrmEULA.SaveMark(CONST Text: string);
VAR Ini: TIniFileEx;
begin
  Ini:= TIniFileEx.Create(INI_SECTION, TAppDataCore.IniFile);
  TRY
    Ini.Write(INI_MARK, TextMark(Text));
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ IfNeverAsked: the result when the INI file has no answer }
class function TfrmEULA.wasAccepted(IfNeverAsked: Boolean): Boolean;
VAR Ini: TIniFileEx;
begin
  Ini:= TIniFileEx.Create(INI_SECTION, TAppDataCore.IniFile);
  TRY
    Result:= Ini.Read(INI_ACCEPTED, IfNeverAsked);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ The text that the form would show: Eula.txt, else the text in the DFM }
class function TfrmEULA.tryCurrentText(OUT Text: string): Boolean;
VAR
  Form: TfrmEULA;
  EulaPath: string;
begin
  Text:= '';
  EulaPath:= AppData.AppSysDir + EULA_FILENAME;
  TRY
    if FileExists(EulaPath)
    then Text:= StringFromFile(EulaPath)
    else
      begin
        Form:= TfrmEULA.Create(NIL);       { Never shown }
        TRY
          Text:= Form.FLicenseText;
        FINALLY
          FreeAndNil(Form);
        END;
      end;
  EXCEPT
    on E: EStreamError do AppDataCore.LogError('TfrmEULA: cannot read ' + EulaPath + ': ' + E.Message);
    on E: EInOutError  do AppDataCore.LogError('TfrmEULA: cannot read ' + EulaPath + ': ' + E.Message);
  END;
  Result:= Trim(Text) <> '';
end;


{ TRUE when AskToAccept was called at an earlier start and got no yes.
  FALSE when the question was never asked: a user of an older version is not stopped. }
class function TfrmEULA.MustAskAgain: Boolean;
begin
  Result:= NOT wasAccepted(TRUE);
end;


class procedure TfrmEULA.SaveAnswer(IsAccepted: Boolean);
VAR Ini: TIniFileEx;
begin
  Ini:= TIniFileEx.Create(INI_SECTION, TAppDataCore.IniFile);
  TRY
    Ini.Write(INI_ACCEPTED, IsAccepted);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ Changes the form from 'OK' to 'I accept' and a second button that says no.
  The focus goes to the text and no button is the default one, so Enter cannot accept by accident. }
procedure TfrmEULA.SetAcceptMode;
begin
  FAcceptMode:= TRUE;
  btnOK.Caption:= 'I accept';
  btnOK.Hint   := '';
  btnOK.Default:= FALSE;
  ClientHeight := ClientHeight + btnDecline.Height + btnDecline.Margins.Top + btnDecline.Margins.Bottom;   { The text keeps its height }
  btnDecline.Top:= ClientHeight;       { Below btnOK: both have alBottom }
  btnDecline.Visible:= TRUE;
  mmoLicense.WordWrap  := TRUE;        { The user must be able to read each line without scrolling sideways }
  mmoLicense.ScrollBars:= ssVertical;
  ActiveControl:= mmoLicense;
end;


procedure TfrmEULA.FormCreate(Sender: TObject);
var
  EulaPath: string;
begin
  Assert(FormStyle = fsStayOnTop, 'EULA form must be fsStayOnTop!');

  { Load external EULA text if available }
  EulaPath:= AppData.AppSysDir + EULA_FILENAME;
  if FileExists(EulaPath) then
   begin
    FLicenseText:= StringFromFile(EulaPath);
    mmoLicense.Text:= FLicenseText;
   end
  else FLicenseText:= mmoLicense.Text;
end;


{ The flag, not the ModalResult, holds the answer: Close sets ModalResult to mrCancel for both buttons }
procedure TfrmEULA.btnOKClick(Sender: TObject);
begin
  FAccepted:= FAcceptMode;
  Close;
end;


procedure TfrmEULA.btnDeclineClick(Sender: TObject);
begin
  Close;
end;


procedure TfrmEULA.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= TCloseAction.caFree;
end;


{ Closes the form when user presses Escape or Enter.
  In the accept mode Escape means no, and Enter only clicks the button that has the focus. }
procedure TfrmEULA.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (Key = VK_ESCAPE)
  OR ((Key = VK_RETURN) AND NOT FAcceptMode)
  then Close;
end;




end.
