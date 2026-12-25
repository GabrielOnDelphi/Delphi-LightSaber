UNIT FormTranslatorIniEditor;

{=============================================================================================================
   2026.12.24
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   INI TRANSLATION FILE EDITOR

   A simple text editor for viewing and editing translation INI files.
   Shown after creating or auto-translating, or when user wants to manually edit.

   USAGE:
     TfrmTranslatorIniEditor.ShowEditor(FileName);
=============================================================================================================}

INTERFACE
{$DENYPACKAGEUNIT ON}

USES
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.IOUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  LightCore, LightVcl.Common. Translate, LightCore.TextFile, LightVcl.Common.Clipboard;

TYPE
  TfrmTranslatorIniEditor = class(TForm)
    Splitter: TSplitter;
    pnlRight: TPanel;
    mmoValues: TMemo;
    Panel2: TPanel;
    btnCopyRight: TButton;
    Panel3: TPanel;
    mmoLangEditor: TMemo;
    Panel1: TPanel;
    btnSaveEditor: TButton;
    btnApplyEdits: TButton;
    btnCopy: TButton;
    btnValues: TButton;
    procedure btnSaveEditorClick(Sender: TObject);
    procedure btnApplyEditsClick(Sender: TObject);
    procedure btnCopyClick(Sender: TObject);
    procedure btnCopyRightClick(Sender: TObject);
    procedure btnValuesClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure FormDestroy(Sender: TObject);
  private
    FCurLangFile: string;
    FDiskText: string;       { The text of FCurLangFile when this window read or wrote it last. Empty when the file did not exist }
    function  SaveEditor: Boolean;
    procedure WMQueryEndSession(var Message: TWMQueryEndSession); message WM_QUERYENDSESSION;
  public
    class procedure ShowEditor(const FileName: string); static;
    procedure LoadFile(const FileName: string);
    function  CloseQuery: Boolean; override;
  end;


IMPLEMENTATION {$R *.dfm}
USES
  LightVcl.Visual.AppData, LightVcl.Common.Dialogs;


class procedure TfrmTranslatorIniEditor.ShowEditor(const FileName: string);
var
  Editor: TfrmTranslatorIniEditor;
begin
  Editor:= TfrmTranslatorIniEditor.Create(Application); //todo 1: use AppData
  TRY
    Editor.LoadFile(FileName);
  EXCEPT
    FreeAndNil(Editor);   { A file that cannot be read must not leave a hidden editor behind }
    RAISE;
  END;
  Editor.Tag:= DontTranslate;
  Editor.Show;
end;


procedure TfrmTranslatorIniEditor.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= TCloseAction.caFree;
end;


{ When the program or Windows closes, the VCL frees this window without asking CloseQuery.
  Unsaved text then goes to a copy, for example German.ini.unsaved, never into the language file itself. }
procedure TfrmTranslatorIniEditor.FormDestroy(Sender: TObject);
begin
  if (FCurLangFile <> '')
  AND mmoLangEditor.Modified
  then StringToFile(FCurLangFile + '.unsaved', mmoLangEditor.Text, woOverwrite, wpOn);
end;


{ Unsaved text: only an answer of the user closes the window.
  When nobody can answer (AppData.Unattended) MesajGeneric returns 0, which counts as Cancel. }
function TfrmTranslatorIniEditor.CloseQuery: Boolean;
begin
  Result:= inherited CloseQuery;
  if NOT Result
  OR (FCurLangFile = '')
  OR NOT mmoLangEditor.Modified
  then EXIT;

  case MesajGeneric('Save the changes to ' + ExtractFileName(FCurLangFile) + '?', '', MB_ICONQUESTION or MB_YESNOCANCEL) of
    mrYes: Result:= SaveEditor;
    mrNo : mmoLangEditor.Modified:= FALSE;    { The user gives the text up: FormDestroy must not keep a copy }
    else   Result:= FALSE;
  end;
end;


{ The inherited handler answers with CloseQuery, whose question would hold up the shutdown of Windows }
procedure TfrmTranslatorIniEditor.WMQueryEndSession(var Message: TWMQueryEndSession);
begin
  Message.Result:= 1;
end;


procedure TfrmTranslatorIniEditor.LoadFile(const FileName: string);
begin
  FCurLangFile:= FileName;

  if FileName <> ''
  then Caption:= 'Editor: ' + ExtractFileName(FileName)
  else Caption:= 'No file loaded';

  btnSaveEditor.Enabled:= FileName <> '';
  btnApplyEdits.Enabled:= FileName <> '';

  FDiskText:= '';
  if FileExists(FileName) then
    begin
      FDiskText:= StringFromFile(FileName);
      mmoLangEditor.Text:= FDiskText;
    end;
  mmoLangEditor.Modified:= FALSE;
end;


{ Returns FALSE when the file was not written, because it has a newer text that the user wants to keep }
function TfrmTranslatorIniEditor.SaveEditor: Boolean;
begin
  Assert(FCurLangFile <> '', 'No file to save');
  Assert(System.IOUtils.TPath.HasValidFileNameChars(ExtractFileName(FCurLangFile), FALSE));

  { "Auto translate" or a second editor window can have written the file since this window read it }
  if FileExists(FCurLangFile)
  AND (StringFromFile(FCurLangFile) <> FDiskText)
  AND NOT MesajYesNo('The file ' + ExtractFileName(FCurLangFile) + ' was changed after you opened it here.' + CRLF +
                     'Overwrite it with the text of this window? The newer text of the file will be lost.')
  then EXIT(FALSE);

  StringToFile(FCurLangFile, mmoLangEditor.Text, woOverwrite, wpOn);
  FDiskText:= StringFromFile(FCurLangFile);
  mmoLangEditor.Modified:= FALSE;
  Caption:= 'Editor: ' + ExtractFileName(FCurLangFile) + ' (saved)';
  Result:= TRUE;
end;


procedure TfrmTranslatorIniEditor.btnSaveEditorClick(Sender: TObject);
begin
  SaveEditor;
end;


procedure TfrmTranslatorIniEditor.btnApplyEditsClick(Sender: TObject);
begin
  if NOT SaveEditor then EXIT;
  AppData.Translator.CurLanguage:= FCurLangFile;
  AppData.Translator.LoadTranslation(TRUE);  { Force reload even if same language }
end;


procedure TfrmTranslatorIniEditor.btnCopyClick(Sender: TObject);
begin
  StringToClipboard(mmoLangEditor.Text);
end;


procedure TfrmTranslatorIniEditor.btnCopyRightClick(Sender: TObject);
begin
  StringToClipboard(mmoValues.Text);
end;


procedure TfrmTranslatorIniEditor.btnValuesClick(Sender: TObject);
VAR
  s, Output: string;
begin
  Output:= '';
  for s in mmoLangEditor.Lines DO
    if Pos('=', s) > 0
    then Output:= Output + CopyFrom(s, '=', Length(s), FALSE) + CRLF
    else Output:= Output + s + CRLF;

  mmoValues.Text:= Output;
  pnlRight.Visible:= NOT pnlRight.Visible;
end;


end.
