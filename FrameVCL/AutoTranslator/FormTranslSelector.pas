UNIT FormTranslSelector;

{=============================================================================================================
   2026.11.02
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   LANGUAGE SELECTOR FORM

   Allows users to choose a language/translation file from available options.
   Works with LightVcl.Translate.pas translation engine.

   USAGE:
     Call TfrmTranslSelector.ShowAsModal to display the language selection dialog.
     The TTranslator instance must be created before calling this.

   FEATURES:
     - Lists all .ini translation files from the Lang folder
     - Remembers and pre-selects the last used language
     - Shows translator credits after selection
     - Links to TfrmTranslEditor for creating new translations

   DEFAULT LANGUAGE:
     The English.ini file can be empty! In this case the program uses design-time strings.
     Note: A program restart may be necessary when switching to default English.

   NOTES:
     Don't add dependencies to CubicVisualControls here!

   RELATED:
     - LightVcl.Translate.pas - Translation engine
     - FormTranslEditor.pas - Translation editor form
=============================================================================================================}

INTERFACE
{$DENYPACKAGEUNIT ON}

USES
  System.SysUtils, System.Classes,
  Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.Controls,
  LightVcl.Visual.AppDataForm, LightVcl.Common.Translate;

TYPE
  TfrmTranslSelector = class(TLightForm)
    btnApplyLang: TButton;
    btnRefresh  : TButton;
    btnTranslate: TButton;
    grpChoose   : TGroupBox;
    lblAuthors  : TLabel;
    ListBox     : TListBox;
    Panel2      : TPanel;
    procedure ListBoxDblClick  (Sender: TObject);
    procedure btnApplyLangClick(Sender: TObject);
    procedure btnRefreshClick  (Sender: TObject);
    procedure btnTranslateClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure FormActivate(Sender: TObject);
    procedure FormCreate(Sender: TObject);
  private
    function GetSelectedFileName: string;
    function GetSelectedFilePath: string;
    procedure ApplyLanguage;
  protected
    function populateFrom(const Folder: string): Boolean;
  public
    function IsEnglish: Boolean;
    function PopulateLanguageFiles: Boolean;
    class procedure ShowAsModal; static;
  end;




IMPLEMENTATION {$R *.dfm}

USES
  LightCore, LightCore.AppData, LightCore.LogTypes, LightVcl.Visual.AppData, LightVcl.Common.Dialogs, LightCore.IO, LightVcl.Common.IO, FormTranslEditor;


{ Shows the language selector form as a modal dialog }
class procedure TfrmTranslSelector.ShowAsModal;
begin
  Assert(AppData.Translator <> NIL, 'Translator must be initialized before showing selector');
  AppData.CreateFormModal(TfrmTranslSelector);
end;


procedure TfrmTranslSelector.FormCreate(Sender: TObject);
begin
  { Hide translation editor button on first run (no settings yet) }
  btnTranslate.Visible:= NOT AppData.RunningFirstTime;
  btnRefresh.Visible:= btnTranslate.Visible;
  PopulateLanguageFiles;
  Tag:= DontTranslate;
end;


procedure TfrmTranslSelector.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= TCloseAction.caFree;
end;







{-------------------------------------------------------------------------------------------------------------
   APPLY LANGUAGE
-------------------------------------------------------------------------------------------------------------}

procedure TfrmTranslSelector.ListBoxDblClick(Sender: TObject);
begin
  ApplyLanguage;
end;


{ Applies the selected language file to the application.
  Shows translator credits after successful application. }
procedure TfrmTranslSelector.ApplyLanguage;
begin
  if ListBox.ItemIndex < 0 then EXIT;

  if GetSelectedFileName = ''
  then MessageInfo('Please select a language!')
  else
    if FileExistsMsg(GetSelectedFilePath)
    then
      begin
        { A file that cannot be read raises before the translator changes anything: the current language stays }
        TRY
          AppData.Translator.CurLanguage:= AppData.Translator.GetLangFolder + GetSelectedFileName;
        EXCEPT
          on E: EStreamError do
           begin
            AppDataCore.LogError('ApplyLanguage [' + GetSelectedFilePath + ']: ' + E.ClassName + ' - ' + E.Message);
            MessageWarning('Cannot load language file!' + CRLF + E.Message);
            EXIT;
           end;
          on E: EEncodingError do
           begin
            AppDataCore.LogError('ApplyLanguage [' + GetSelectedFilePath + ']: ' + E.ClassName + ' - ' + E.Message);
            MessageWarning('Cannot load language file!' + CRLF + E.Message);
            EXIT;
           end;
        END;
        lblAuthors.Caption:= 'Translated by: ' + AppData.Translator.Authors;
        lblAuthors.Visible:= TRUE;
      end;
end;


procedure TfrmTranslSelector.btnApplyLangClick(Sender: TObject);
begin
  ApplyLanguage;
  Close;
end;







{-------------------------------------------------------------------------------------------------------------
   UTILS
-------------------------------------------------------------------------------------------------------------}

{ Returns the full path to the selected language file, or empty string if none selected }
function TfrmTranslSelector.GetSelectedFilePath: string;
begin
  if ListBox.ItemIndex < 0
  then Result:= ''
  else Result:= AppData.Translator.GetLangFolder + GetSelectedFileName;
end;


{ Returns the file name (with .ini extension) of the selected language, or empty string if none selected }
function TfrmTranslSelector.GetSelectedFileName: string;
begin
  if ListBox.ItemIndex < 0
  then Result:= ''
  else Result:= ListBox.Items.Strings[ListBox.ItemIndex] + '.ini';
end;


{ Returns True if the selected language is English }
function TfrmTranslSelector.IsEnglish: Boolean;
begin
  if ListBox.ItemIndex < 0
  then Result:= TRUE
  else Result:= SameText('English', ListBox.Items.Strings[ListBox.ItemIndex]);
end;


{ Populates the listbox with available language files from the Lang folder.
  Pre-selects the previously used language if available, otherwise selects the first one.
  Returns False if no language files were found. }
function TfrmTranslSelector.PopulateLanguageFiles: Boolean;
begin
  Result:= populateFrom(AppData.Translator.GetLangFolder);
end;


{ laNever: FormActivate comes here at each activation of this window. A log window that pops up would take the focus every time. }
function TfrmTranslSelector.populateFrom(const Folder: string): Boolean;
var
  iLastLang: Integer;
  Files: TStringList;
begin
  ListBox.Clear;

  { The Lang folder is missing until the first translation is saved, and ListFilesOf raises on a missing folder }
  if NOT DirectoryExists(Folder) then
    begin
      AppData.LogWarn('No language files detected in ' + Folder, laNever);
      EXIT(FALSE);
    end;

  { Read all .ini files in Lang folder }
  Files:= ListFilesOf(Folder, '*.ini', True, FALSE);
  try
    if Files.Count = 0
    then AppData.LogWarn('No language files detected in ' + Folder, laNever);

    { Remove path & extension, then populate the list box }
    for var s in Files do
      ListBox.Items.Add(ExtractOnlyName(s));
  finally
    FreeAndNil(Files);
  end;

  { Pre-select appropriate language }
  if ListBox.Items.Count > 0 then
    begin
      iLastLang:= ListBox.Items.IndexOf(ExtractOnlyName(AppData.Translator.CurLanguageName));
      if iLastLang < 0
      then
        begin
          { Pre-select the first language in the list }
          ListBox.Selected[0]:= True;  //ToDo: Pre-select the English lang preferentially
          ListBox.ItemIndex:= 0;
        end
      else
        begin
          { Pre-select the last language used }
          ListBox.Selected[iLastLang]:= True;
          ListBox.ItemIndex:= iLastLang;
        end;
    end;

  Result:= ListBox.Items.Count > 0;
end;



procedure TfrmTranslSelector.btnRefreshClick(Sender: TObject);
begin
  PopulateLanguageFiles;
end;


procedure TfrmTranslSelector.FormActivate(Sender: TObject);
begin
  PopulateLanguageFiles;
end;


procedure TfrmTranslSelector.btnTranslateClick(Sender: TObject);
begin
  TfrmTranslEditor.ShowEditor;
end;



end.
