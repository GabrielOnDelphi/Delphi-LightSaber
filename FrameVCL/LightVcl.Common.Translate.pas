unit LightVcl.Common.Translate;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com

--------------------------------------------------------------------------------------------------------------
   AUTOMATIC LANGUAGE TRANSLATOR ENGINE FOR DELPHI [LightSaber]

   RTTI-based translation system for VCL applications.

-----------------------------------------------------------------------------------------

   **DESCRIPTION**

     This class translates all components (on a form) that have a text-like property
     (for example: TLabel.Caption, TLabel.Hint, TMenuItem.Caption).
     It does this automatically (no code necessary) for all forms created with AppData.CreateForm().
     The text is stored in an INI file.
     In the future the INI file will be sent to DeepL or GoogleTranslate (via API) for automatic translation.

-----------------------------------------------------------------------------------------

   **Features**

     Changes the GUI language live, without the need to restart the app.

     Embedded tools:
        It offers a "translation editor" form. See: FormTranslEditor.pas
        It offers a "translation selector" form. See: FormTranslSelector.pas
        The user can create their own translations easily (with the above mentioned utility).
        The text translated can be seen live, as we translate it (press Apply).

     Instant translations:
        TO BE IMPLEMENTED!
        Press the "Translate to xyz language" button. The GUI text is sent to "Google Translate" (API)
        and seconds later the GUI switches to that new language.

     RTTI-based
        Supports everything:
          Support for multiple properties (Caption, TextHint, or Hint).
          Support for ANY classic Delphi control (TButton, TLabel, TCheckbox, etc) that implements those properties.
          Support for ANY classic Delphi component (TMenu, TAction, etc)
          Support for ANY custom-made/3rd party Delphi component

     Programmer perspective
        Easy to integrate
        Zero lines of code necessary!
        Low dependency
        Full Unicode support
        Clean code, documented, tested (mostly) & Demo app

     User perspective
        Easy to use
        All text is automatically saved to an INI file.
        The user does not have to collect the text manually from the screen.
        No room for errors (missed/hidden text).
        See 'README AutoTranslator.md' for translation tips and documentation.


   **Texts that are in no form section: the section [Texts]**

     The section of a form holds one line per control. It cannot hold the text of a control that code creates, a window title, or the lines of a drop-down list.
     Those texts are in one common section, [Texts], where the key is the English text itself:
        [Texts]
        Settings=Einstellungen
     A '=' in the English text is written as '~' in the key, because the first '=' of an INI line ends the key. An ENTER is written as CRLF, as in the other sections.
     A text without a line in [Texts] stays English. A language file without [Texts] changes nothing.
     LoadTranslation applies [Texts] to: the window title, Caption, Hint and TextHint of every control (also of controls inside another control), the lines of a TComboBox, the On/Off text of a TToggleSwitch.
     It replaces only a text that is equal to a key, so a title that holds a file name is left alone. For a text that code builds, use trs('English text').
     For a form that code builds (no DFM), call TranslateForm(Form) after its controls exist.
     Two English texts must not have the same translation: the way back to English could not tell them apart.
     SaveTranslation adds nothing to this section and keeps it as it is, also with Overwrite = TRUE.

   **Limitations**  
   
       1. Cannot translate forms that are not live (naturally)  
          Proposed solution: Add a flag like TTranslator.LiveTranslation.
          When a new form is created it will check the flag.
          If the flag is true, the form will save itself to the English INI file.
  
       2. Strings inside the source code will not be translated automatically (naturally)
          Proposed solution: Add a function that can read strings from the INI file. Add support for something similar to the Format(%s %f Fd) Delphi function.  
          Proposed solution: If the strings are embedded as resources, we can translate them live.  
  
--------------------------------------------------------------------------------------------------------------

   **HOW TO USE IT**

    * Automatically

         AppData will automatically create the Translator object.
         Create a new form with AppData.CreateForm(). This will take care of everything. Seriously!

         Check LightCore.AppData.pas and LightVcl.Visual.AppData.pas for more info.

    * Manually

         procedure TForm1.FormCreate;
         begin
          Translator:= TTranslator.Create(AppData);
          Translator.LoadTranslation(Form1);
          FreeAndNil(Translator);
         end;

    * To save all live forms to the INI file to be translated:

        a. Call Translator.SaveTranslation;                    //Note: Only currently existing/live forms will be saved to disk.
        b. Manually translate the text (or use www.DeepL.com). There is a helper tool in FormTranslEditor.pas.  https://github.com/DeveloppeurPascal/DeepL4Delphi
        c. Place the newly translated file in the 'Lang' folder. The program will discover the new file when the  New -> TfrmTranslSelector.ShowAsModal procedure is called (no need to restart).


    * Let the user switch the language:

        a. Call TfrmTranslSelector.ShowAsModal
        b. Languages are switched 'Live'. No need to restart the program.


--------------------------------------------------------------------------------------------------------------  
  
    **INFO**  
       The path where the translation files are stored, is returned by GetLangFolder().
       If no translation is found in the INI file for a GUI control, its text will be left untranslated.  
       Mark controls that should not be translated (for ex, labels that will have their caption changed dynamically) with Tag=128  
  
    **WARNING**  
       Make sure you make your GUI controls (labels, buttons, etc) large enough. Some languages require more space (more characters) than others.  
  
    **TESTER**
       LightSaber\Demo\Tester AutoTranslator\AutoTranslatorDemo.dpr

-------------------------------------------------------------------------------------------------------------}

{ToDo 1:
  Add support for strings in PAS files.
  Ideas:
     1. Have a tool to parse all PAS files for ShowMessage.
        We can know where the text resides (which unit) by using TObject.UnitName. https://stackoverflow.com/questions/73892045/can-a-routine-know-the-unit-where-it-runs
     2. Save the strings as Const in a single PAS file.
        Have a PAS file for each language.
        Issue: requires program recompilation!
     3. Save the strings as static resources (stringresource).
        Have a tool to parse all PAS files and extract the strings.
     4!
     Const
       Unique_IDx: TLangID = 'Unique_str_as_ID';  // 'Real text string' so the human transaltor can understand it + instructions for human.  //#TextChanged directive

       Call:
          ShowMessage(Trs(Unique_str_as_ID));
          or
          MessageInfo(Unique_str_as_ID);

       'Unique_str_as_ID' is then loaded from a INI or CSV files (one per language) in the following format: Unique_IDx = 'some text'.
       If the string is not found in the INI file the const is used and a warning is logged.
        Create a function Trs(TextID) that will take the ID and return the text based on the installed language.
        Pass the Const identifier.
        The Trs function can be integrated directly into an overloaded variant of the MessageInfo() procedure.
      5.
         Variation on the (4) idea.
         Put the Unique_str_as_ID in an external ini file (EN): 57 = 'String to translate.'
         An external tool will pickup the numbers and generate other ini files (DE, CH, RO, ES).
         At runt time, at language selection, we read the appropriate file and load all the strings in a TDictionary, so locating the string this way will be very fast.
         I can have a comment to indicate that a line was changed so the translator can see it. Once the translation is updated, the comment will be deleted by the tool.
         What will happen wit conflicting numbers?}


//ToDo 1: Make program work even if there is no default (EN) file in the Lang folder
//todo 3: I need special labels, with two fields: one that is static and needs to be translated, and one that is dynamic and does not appear in the INI file. Example: "Battery status: 30%" . The 30% is the dynamic part
//ToDo 4: When the program starts, the default selected language should be system's language.
//todo 4: don't save internet labels: inetCodecFFD.Hint=https://sourceforge.net/projects/ffdshow-tryout/files/latest/download
//ToDo 5: Should I save forms individually or all in one INI file?
//ToDo 5: With BioniX I might reach the 64KB limit of the INI file (50KB for Sp, 46KB for En). Use own format.


{
BUG:
  The translation for the caption holding the version of BioniX (in AutoUpdater form) was loaded from the translator.
  Details: Now I load the translation later, after the forms have been fully initialized,
           in TTranslator.LoadTranslation(FileName) via uInitialization.LateInitialization

   Dirty fix:
      * Make sure I load the translation EARLY before I do any initialization to the form where I might change the Caption of labels.
      * Call TTranslator.LoadTranslation every time I create a form

   Full fix:
      * Set control's Tag to 128 so it will be excluded from the translation. Problem: it will remain permanently untranslated.
      * Set control's caption via GetLangStr() dynamically.
}

INTERFACE

USES
  System.Classes, System.SysUtils, System.IniFiles, System.TypInfo, System.Generics.Collections,
  Vcl.Forms, Vcl.StdCtrls, Vcl.Menus, Vcl.ExtCtrls,
  LightCore.AppData;

{ Bitwise constants for TControl.Tag }
CONST
   DontTranslate= 128; { 128 = binary 1000 0000 } {Note: in Delphi11 we can write it directly as a binary literal: %10000000 }

TYPE
 TTranslator = class(TObject)
  private
    class VAR FMain: TTranslator;   // The first translator created: the one of AppData
  private
    FCurLanguage: string;           // The language currently used for translation. Full path. Example: c:\AppName\Lang\German.ini
    LastLanguage: string;           // Used to skip translating a form when it is already in the chosen language.  THIS IS A SHORT NAME
    FOnTranslationLoaded: TNotifyEvent;
    FAppData: TAppDataCore;
    FLanguageToSave: string;        // Not empty: the language file the destructor saves as Last_Language instead of CurLanguageName. Set when LoadLastTranslation falls back from a file that could not be read. THIS IS A SHORT NAME
    FNoSection: TStringList;        // The forms already logged as missing from a language file: file name + form name. One log line each.
    FResetToEnglish: Boolean;       // TRUE while setCurLanguage applies English under the new language: a form missing there is not logged
    FKeepExisting: Boolean;         // TRUE while SaveTranslation adds to an existing file: a line that has a text is not replaced
    FTexts: TDictionary<string, string>;     // The section [Texts] of the current language. Key: the English text, see textKey
    FEnglish: TDictionary<string, string>;   // The way back: the texts of the previous language -> English
    FTextsFile: string;             // The language file that FTexts holds. Full path
    procedure loadTexts(Ini: TMemIniFile);
    procedure clearAllButTexts(Ini: TMemIniFile);
    function  toEnglish(CONST OldText: string): string;
    procedure translateTexts(Component: TComponent);
    procedure translateTextProp(Instance: TObject; CONST PropName: string);
    procedure translateItems(Combo: TComboBox);
    procedure WriteComponent(Component: TComponent; CONST ParentName, Section: string; Ini: TMemIniFile);
    procedure ReadComponent(Component: TComponent; CONST ParentName, Section: string; Ini: TMemIniFile);
    procedure WriteProperty (Component: TComponent; CONST ParentName, PropertyType, Section: string; Ini: TMemIniFile);
    procedure ReadProperty  (Component: TComponent; CONST ParentName, PropertyType, Section: string; Ini: TMemIniFile);

    procedure setCurLanguage(const Value: string);
    function  getCurLanguage: string;
    procedure saveFormTranslation (Form: TForm; Ini: TMemIniFile);
    function  hasTextToKeep(Ini: TMemIniFile; CONST Section, Ident: string): Boolean;
    function  ReadString(CONST Identifier, DefaultVal: string): string;
    procedure WriteString(const Identifier, s: string);
    procedure logUnreadable(CONST FileName: string; E: Exception);
    procedure logNoSection (CONST Section: string);
  public
    Authors: string;                // Credits the author of the current translation file
    DontSaveEmpty: Boolean;         // Don't save text properties that are empty
    ParseCtrlsWithAction: boolean;  // If true, save to ini all controls even if they have an assigned action. If false, we let the associated action to set control's caption/hint

    constructor Create(aAppData: TAppDataCore);
    destructor Destroy; override;


    procedure LoadDefaultTranslation;
    procedure LoadLastTranslation;
    procedure LoadTranslation (Form: TForm; ForceLoad: Boolean= FALSE);            overload;
    procedure LoadTranslation (ForceLoad: Boolean= FALSE);                         overload;
    procedure SaveTranslation (CONST FileName: string; Overwrite: Boolean= TRUE);

    function  Text(CONST English: string): string;                                // The translation from the section [Texts]. The same text when there is none
    function  DefaultLang    : string;                                            // Returns 'English.ini'
    function  GetLangFolder  : string;
    property  CurLanguageName: string read getCurLanguage;                        // Only name. Example: FileName.ini
    property  CurLanguage    : string read FCurLanguage write setCurLanguage;     // The file currently used for translation. Example: c:\AppName\Lang\FileName.ini (full path)

    property  OnTranslationLoaded: TNotifyEvent read FOnTranslationLoaded write FOnTranslationLoaded;
    class property Main: TTranslator read FMain;                                  // The translator of the program. NIL in a program without translator
 end;


procedure TranslateForm(Form: TForm);


function trs(CONST s: string): string;



{ Opens a language file, also an old ANSI one and a UTF-8 one without a BOM. Details at the body. The caller frees the object. }
function OpenLangFile(CONST FileName: string): TMemIniFile;


IMPLEMENTATION

USES
   LightCore, LightCore.IO, LightCore.LogTypes,
   LightVcl.Common.IniFile, LightVcl.Common.VclUtils;

CONST
   NoLanguage = 'No_Language';



constructor TTranslator.Create(aAppData: TAppDataCore);
begin
  inherited Create;
  if aAppData = NIL
  then raise Exception.Create('TTranslator.Create: aAppData parameter cannot be nil');

  FAppData:= aAppData;
  FNoSection:= TStringList.Create;
  FTexts  := TDictionary<string, string>.Create;
  FEnglish:= TDictionary<string, string>.Create;
  DontSaveEmpty:= TRUE;
  if FMain = NIL
  then FMain:= Self;
  FCurLanguage:= GetLangFolder + ReadString('Last_Language', DefaultLang); // Set the last used language. If none, default to English
end;


destructor TTranslator.Destroy;
begin
  if FMain = Self
  then FMain:= NIL;

  if Assigned(FAppData) then
    if FLanguageToSave <> ''
    then WriteString('Last_Language', FLanguageToSave)
    else WriteString('Last_Language', CurLanguageName);
  FreeAndNil(FNoSection);
  FreeAndNil(FTexts);
  FreeAndNil(FEnglish);
  inherited Destroy;
end;





{--------------------------------------------------------------------------------
  Main functions
--------------------------------------------------------------------------------}

{ Opens a language file. TMemIniFile reads a file without a BOM as ANSI, so a UTF-8 file that an editor saved without a BOM would show broken accents.
  A file without a BOM is read as UTF-8 when all its bytes are valid UTF-8. Any other file (UTF-8 or UTF-16 with a BOM, ANSI) is left to TMemIniFile.
  Raises EFOpenError on a locked file and EEncodingError on invalid UTF-8 after a UTF-8 BOM. A missing file gives an empty object, as in TMemIniFile. }
function OpenLangFile(CONST FileName: string): TMemIniFile;
VAR
  Stream: TFileStream;
  Bytes: TBytes;
  Encoding: TEncoding;
begin
  Encoding:= NIL;
  if FileExists(FileName) then
   begin
    Stream:= TFileStream.Create(FileName, fmOpenRead OR fmShareDenyWrite);
    TRY
      SetLength(Bytes, Stream.Size);
      Stream.ReadBuffer(Bytes, 0, Length(Bytes));
    FINALLY
      FreeAndNil(Stream);
    END;

    if (Length(Bytes) > 0)
    AND (TEncoding.GetBufferEncoding(Bytes, Encoding) = 0)     { No BOM. Encoding is now the default of the system }
    AND (TEncoding.UTF8.GetCharCount(Bytes) > 0)               { 0 = at least one byte is not valid UTF-8 }
    then Encoding:= TEncoding.UTF8
    else Encoding:= NIL;
   end;

  Result:= TMemIniFile.Create(FileName, Encoding);
end;


{ Sets the current language and immediately reloads the translation of every live form.
  Value must be the FULL path to the language INI file, for example c:\App\Lang\German.ini
  English is applied first as the design-time baseline, then the target language: without that reset, a control whose text is missing from the target INI would keep the text of the PREVIOUS language. }
procedure TTranslator.setCurLanguage(const Value: string);
VAR EnglishPath: string;
begin
  Assert(Pos(PathDelim, Value) > 0, 'CurLanguage var must contain the full path!');

  { Read the new file once BEFORE anything changes. A file that cannot be read (locked, bad encoding) raises here,
    so the language in use, and the Last_Language the destructor saves, stay the previous ones. }
  VAR Probe:= OpenLangFile(Value);
  FreeAndNil(Probe);

  { First reset to English baseline to clear any leftover text from the previous language }
  EnglishPath:= GetLangFolder + DefaultLang;
  if NOT SameText(ExtractFileName(Value), DefaultLang)
  AND FileExists(EnglishPath) then
   begin
    FCurLanguage:= EnglishPath;
    FResetToEnglish:= TRUE;
    TRY
      LoadTranslation(TRUE);
    FINALLY
      FResetToEnglish:= FALSE;
    END;
   end;

  { Now apply the target language }
  FCurLanguage:= Value;
  LoadTranslation(TRUE);
  FLanguageToSave:= '';   { A language set here is the one to save, also when it is the fallback language itself }
end;


function TTranslator.getCurLanguage: string;
begin
  Result:= ExtractFileName(FCurLanguage);
end;


{ Used as the default in ReadString when the INI holds no Last_Language. }
function TTranslator.DefaultLang: string;
begin
  Result:= 'English.ini';
end;


procedure TTranslator.LoadDefaultTranslation;
begin
  CurLanguage:= GetLangFolder + DefaultLang;
end;


{ This will show the 'Choose language' dlg if this is the first time when the application starts.
  TAppData.Create calls it before AppData.Run, where no handler catches an exception, so a language file that exists but cannot be read (locked, invalid UTF-8) must not raise here:
  it logs a warning and falls back to the default language. When the default file cannot be read either, the forms keep their design-time text.
  The fallback is for this run only: the destructor still saves the file that could not be read, so a file locked for one start (an antivirus scan) does not cost the user their language. }
procedure TTranslator.LoadLastTranslation;
VAR LastName: string;
begin
 if CurLanguageName = NoLanguage
 then //FormTranslSelector. New -> TfrmTranslSelector.ShowAsModal
 else
   begin
     LastName:= CurLanguageName;

     if FileExists(CurLanguage) then
       TRY
         LoadTranslation;
         EXIT;
       EXCEPT
         on E: EStreamError   do logUnreadable(CurLanguage, E);
         on E: EEncodingError do logUnreadable(CurLanguage, E);
       END;

     { Could not load the last language file. We go back to default (En), unless the file that failed was the default one }
     if SameText(CurLanguageName, DefaultLang)
     AND FileExists(CurLanguage)
     then EXIT;

     TRY
       LoadDefaultTranslation;
     EXCEPT
       on E: EStreamError   do logUnreadable(GetLangFolder + DefaultLang, E);
       on E: EEncodingError do logUnreadable(GetLangFolder + DefaultLang, E);
     END;

     { A file that exists could not be read: keep it as the user's choice for the next start. A missing file is gone, so the fallback is saved. }
     if FileExists(GetLangFolder + LastName)
     then FLanguageToSave:= LastName;
   end;
end;


{ OpenLangFile raises EFOpenError (an EStreamError) on a locked file and EEncodingError on invalid UTF-8 after a UTF-8 BOM (System.IniFiles: LoadValues has only try..finally) }
procedure TTranslator.logUnreadable(CONST FileName: string; E: Exception);
begin
  TAppDataCore.LogWarn('Translator: cannot read the language file "'+ FileName+ '". '+ E.ClassName+ ': '+ E.Message);
end;


{ The form keeps its design-time text. Usual cause: the form was renamed, or the language file is older than the form.
  laNever: the log window must not open over the program for this. A form without a name has no section by design. }
procedure TTranslator.logNoSection(CONST Section: string);
begin
  if FResetToEnglish
  OR (Section = '')
  OR (FNoSection.IndexOf(CurLanguage+ '|'+ Section) >= 0) then EXIT;

  FNoSection.Add(CurLanguage+ '|'+ Section);
  TAppDataCore.LogWarn('Translator: the language file "'+ CurLanguage+ '" has no section ['+ Section+ '], so this form is not translated.', laNever);
end;


{ Load translation for ALL live forms }
procedure TTranslator.LoadTranslation(ForceLoad: Boolean= FALSE);
begin
 // Skip if the live forms are already in this language
 if (LastLanguage = CurLanguageName)
 AND NOT ForceLoad
 then EXIT;

 VAR IniContainer:= OpenLangFile(CurLanguage);
 TRY
   Authors:= IniContainer.ReadString('Authors', 'Name', 'CubicDesign');
   loadTexts(IniContainer);

   { FormCount       = count of TForm descendants currently displayed on the screen
     CustomFormCount = count of TCustomForm descendants (includes property pages)
     Screen.Forms[] holds only the TForm descendants (FormCount items), never the TCustomForm ones. }
   for VAR i:= 0 to Screen.FormCount - 1 DO
      LoadTranslation(Screen.Forms[i], ForceLoad);

   LastLanguage:= CurLanguageName;
 FINALLY
   FreeAndNil(IniContainer);
 END;

 if Assigned(FOnTranslationLoaded)
 then FOnTranslationLoaded(Self);
end;



{ Load the translation for ONE form.
  Call it for a form that was not alive when the translation was applied, which is the normal case during application startup.
  This overload always applies the translation, even when the form is already in that language: LastLanguage is a whole-application flag and cannot tell whether THIS form was translated.
  ForceLoad is ignored here. It is kept only so that the signature does not change. }
procedure TTranslator.LoadTranslation(Form: TForm; ForceLoad: Boolean= FALSE);
VAR
   i: Integer;
   Section: string;
begin
  Assert(Form <> NIL, 'TTranslator.LoadTranslation: Form parameter cannot be nil');

  if NOT FileExists(CurLanguage)
  then EXIT;

  if Form.Tag = DontTranslate
  then EXIT;  // Check early to avoid unnecessary INI file I/O

  { TAppData.CreateForm calls this before AppData.Run too, so a file that cannot be read leaves the form in its design-time text instead of raising }
  VAR IniContainer: TMemIniFile;
  TRY
    IniContainer:= OpenLangFile(CurLanguage);
  EXCEPT
    on E: EStreamError   do begin logUnreadable(CurLanguage, E); EXIT; end;
    on E: EEncodingError do begin logUnreadable(CurLanguage, E); EXIT; end;
  END;

  TRY
    if NOT SameText(FTextsFile, CurLanguage)
    then loadTexts(IniContainer);
    translateTexts(Form);

    Section:= Form.Name;   // Name of the form that hosts all the controls
    if NOT IniContainer.SectionExists(Section) then
      begin
        logNoSection(Section);
        EXIT;
      end;

    ReadComponent(Form, '', Section, IniContainer);   // Read form's own properties

    // Enumerate children of container
    for i:= 0 to Form.ComponentCount-1 do
       ReadComponent(Form.Components[i], '', Section, IniContainer);
  FINALLY
    FreeAndNil(IniContainer);
  END;
end;



{ Overwrite = TRUE : makes a new file from the live forms. Only the section [Texts] of the old file stays, because it is written by hand.
                     Raises, and changes nothing, when the old file cannot be read (see OpenLangFile).
  Overwrite = FALSE: adds the texts that the file does not have yet. A line that has a text stays as it is. The name of the author is replaced only when Authors is not empty.
  The whole file is written as UTF-8 with a BOM, also when it was ANSI before. }
procedure TTranslator.SaveTranslation(CONST FileName: string; Overwrite: Boolean= true);
VAR
   i: Integer;
   CurForm: TForm;
begin
  ForceDirectoriesE(GetLangFolder); // Create the Lang folder if it is missing, and not one moment sooner. ForceDirectoriesE raises when it cannot, which is right here: the translation file is about to be written into that folder.

  VAR IniContainer:= OpenLangFile(FileName);
  TRY
   if Overwrite
   then clearAllButTexts(IniContainer);
   IniContainer.Encoding:= TEncoding.UTF8;   // For UpdateFile. The text is already read
   FKeepExisting:= NOT Overwrite;
   if (Trim(Authors) <> '')
   OR NOT hasTextToKeep(IniContainer, 'Authors', 'Name')
   then IniContainer.WriteString('Authors', 'Name', Authors);

   // QUESTION: What is the condition for a form to appear in this list? Do the forms created with TForm.Create(Nil) appear here? Test it
   for i:= 0 to Screen.FormCount - 1 DO
    begin
      CurForm:= Screen.Forms[I];
      saveFormTranslation(CurForm, IniContainer);
    end;

    IniContainer.UpdateFile;
  FINALLY
    FKeepExisting:= FALSE;
    FreeAndNil(IniContainer);
  END;
end;


{ TRUE when SaveTranslation must leave this line of the file alone. A line without a text is no translation: ReadProperty ignores it too. }
function TTranslator.hasTextToKeep(Ini: TMemIniFile; CONST Section, Ident: string): Boolean;
begin
  Result:= FKeepExisting
       AND (Trim(Ini.ReadString(Section, Ident, '')) <> '');
end;


procedure TTranslator.saveFormTranslation(Form: TForm; Ini: TMemIniFile);
var
   i: Integer;
   Section: string;
begin
  Assert(Form <> NIL, 'TTranslator.saveFormTranslation: Form parameter cannot be nil');
  Assert(Ini <> NIL, 'TTranslator.saveFormTranslation: Ini parameter cannot be nil');

  if Form.Tag = DontTranslate
  then EXIT;

  Section:= Form.Name;    // Name of the form that hosts all the controls
  WriteComponent(Form, '', Section, Ini);    // Write form's own properties

  // Enumerate children of container
  for i:= 0 to Form.ComponentCount-1 do
     WriteComponent(Form.Components[i], '', Section, Ini);

  Ini.UpdateFile;
end;






{------------------------------------------------------------------------------
   The section [Texts]: texts that have no line in the section of a form
------------------------------------------------------------------------------}
CONST
   TextsSection = 'Texts';


{ The key of an English text in the section [Texts] }
function textKey(CONST English: string): string;
begin
  Result:= ReplaceString(Trim(EnterToCRLF(English)), '=', '~');
end;


{ In memory only: the file changes when the caller saves it }
procedure TTranslator.clearAllButTexts(Ini: TMemIniFile);
VAR
  Sections: TStringList;
  Section: string;
begin
  Sections:= TStringList.Create;
  TRY
    Ini.ReadSections(Sections);
    for Section in Sections DO
      if NOT SameText(Section, TextsSection)
      then Ini.EraseSection(Section);
  FINALLY
    FreeAndNil(Sections);
  END;
end;


{ Reads [Texts]. The texts read before become the way back to English, for the controls that still show them. }
procedure TTranslator.loadTexts(Ini: TMemIniFile);
VAR
  Lines: TStringList;
  i: Integer;
  Translation: string;
  Pair: TPair<string, string>;
begin
  FEnglish.Clear;
  for Pair in FTexts DO
    FEnglish.AddOrSetValue(Pair.Value, CRLFToEnter(ReplaceString(Pair.Key, '~', '=')));

  FTexts.Clear;
  FTextsFile:= CurLanguage;
  Lines:= TStringList.Create;
  TRY
    { Not Ini.ReadString: it ignores the case, so for the key 'open' it returns the translation of 'Open' }
    Ini.ReadSectionValues(TextsSection, Lines);
    for i:= 0 to Lines.Count-1 DO
     begin
      Translation:= CRLFToEnter(Lines.ValueFromIndex[i]);
      if Translation <> ''
      then FTexts.AddOrSetValue(Lines.Names[i], Translation);
     end;
  FINALLY
    FreeAndNil(Lines);
  END;
end;


{ The text without the spaces around it. An ENTER at the end stays, because it is part of the key and of the translation }
function trimSpaces(CONST s: string): string;
begin
  Result:= s.Trim([' ', #9]);
end;


function TTranslator.Text(CONST English: string): string;
VAR Translation: string;
begin
  { The spaces around the text are not in the key. They stay }
  if FTexts.TryGetValue(textKey(English), Translation)
  then Result:= ReplaceString(English, trimSpaces(English), Translation)
  else Result:= English;
end;


{ The way back: a text of the previous language -> English. Any other text is returned as it is }
function TTranslator.toEnglish(CONST OldText: string): string;
VAR English: string;
begin
  if FEnglish.TryGetValue(trimSpaces(OldText), English)
  then Result:= ReplaceString(OldText, trimSpaces(OldText), English)
  else Result:= OldText;
end;


{ Translates one text property. A text of the previous language goes back to English first. }
procedure TTranslator.translateTextProp(Instance: TObject; CONST PropName: string);
VAR OldText, Bare, NewText: string;
begin
  if NOT IsPublishedProp(Instance, PropName) then EXIT;

  OldText:= GetStrProp(Instance, PropName);
  NewText:= Text(toEnglish(OldText));

  { The VCL adds a '&' to the captions of a menu by itself (AutoHotkeys), so the text differs from its key }
  if (NewText = OldText)
  AND (Instance is TMenuItem) then
   begin
    Bare:= StripHotkey(OldText);
    NewText:= Text(toEnglish(Bare));
    if NewText = Bare
    then NewText:= OldText;
   end;

  if NewText <> OldText
  then SetStrProp(Instance, PropName, NewText);
end;


{ Replaces the lines one by one: the selected line stays selected }
procedure TTranslator.translateItems(Combo: TComboBox);
VAR
  i, OldIndex: Integer;
  NewText: string;
begin
  if NOT (Combo.Style in [csDropDownList, csOwnerDrawFixed, csOwnerDrawVariable]) then EXIT;   { In the other styles the user can type, so the program reads the text }

  if GetParentForm(Combo) = NIL then EXIT;                                                   { The lines live in the window of the control. Without a form at the top of its parents it cannot have a window }

  OldIndex:= Combo.ItemIndex;
  for i:= 0 to Combo.Items.Count-1 DO
   begin
    NewText:= Text(toEnglish(Combo.Items[i]));
    if NewText <> Combo.Items[i]
    then Combo.Items[i]:= NewText;
   end;
  if Combo.ItemIndex <> OldIndex
  then Combo.ItemIndex:= OldIndex;
end;


{ Component and everything it owns. A form that another form owns is translated on its own. }
procedure TTranslator.translateTexts(Component: TComponent);
VAR
  i: Integer;
  States: TObject;
begin
  if (FTexts.Count = 0) AND (FEnglish.Count = 0) then EXIT;
  if Component.Tag = DontTranslate then EXIT;

  if ParseCtrlsWithAction
  OR NOT LightVcl.Common.VclUtils.HasAction(Component) then
   begin
    translateTextProp(Component, 'Caption');
    translateTextProp(Component, 'Hint');
    translateTextProp(Component, 'TextHint');
   end;

  if Component is TComboBox
  then translateItems(TComboBox(Component));

  if IsPublishedProp(Component, 'StateCaptions') then      { TToggleSwitch, found by property name, so this unit does not name the class }
   begin
    States:= GetObjectProp(Component, 'StateCaptions');
    translateTextProp(States, 'CaptionOn');
    translateTextProp(States, 'CaptionOff');
   end;

  for i:= 0 to Component.ComponentCount-1 DO
    if NOT (Component.Components[i] is TCustomForm)
    then translateTexts(Component.Components[i]);
end;




{------------------------------------------------------------------------------
   Load translation from INI for the specified component
------------------------------------------------------------------------------}

{ Join the name of a frame to the names of the frames that hold it: 'fraOuter.fraInner' }
function joinParent(CONST ParentName, Name: string): string;
begin
  if ParentName = ''
  then Result:= Name
  else Result:= ParentName+ '.'+ Name;
end;


{ Read translation for this component from INI file.
  ParentName is empty for a component owned by the form.
  A control dropped on a TFrame is owned by the frame, not by the form, so it is not in Form.Components:
  the frame passes its own name as ParentName, and the key becomes FrameName.ControlName.Property, in the section of the form. }
procedure TTranslator.ReadComponent(Component: TComponent; CONST ParentName, Section: string; Ini: TMemIniFile);
VAR
   HasAct: Boolean;
   i: Integer;
begin
  if Component.Tag = DontTranslate then EXIT;

  if Component is TCustomFrame then
    for i:= 0 to Component.ComponentCount-1 do
      ReadComponent(Component.Components[i], joinParent(ParentName, Component.Name), Section, Ini);

  // If an action is assigned, then we don't read this control. We let the action to set its caption/hint.
  HasAct:= LightVcl.Common.VclUtils.HasAction(Component);

  if NOT HasAct
  OR (HasAct AND ParseCtrlsWithAction) then
   begin
    ReadProperty(Component, ParentName, 'Hint',     Section, Ini);
    ReadProperty(Component, ParentName, 'TextHint', Section, Ini);
    ReadProperty(Component, ParentName, 'Caption1', Section, Ini);   { The two label texts of a TCubicSpinEditSplit, found by property name, so this unit does not name the class }
    ReadProperty(Component, ParentName, 'Caption2', Section, Ini);

    // Translate Caption for controls, but not for TForm (form title bar may contain version info etc.)
    if NOT Component.InheritsFrom(TCustomForm)
    then ReadProperty(Component, ParentName, 'Caption', Section, Ini);

    if Component.InheritsFrom(TCustomLabeledEdit)
    then ReadProperty(TCustomLabeledEdit(Component).EditLabel, joinParent(ParentName, Component.Name), 'Caption', Section, Ini);
   end;
end;


{ Write the text (caption, hint, etc) of this component to INI file. ParentName: see ReadComponent }
procedure TTranslator.WriteComponent(Component: TComponent; CONST ParentName, Section: string; Ini: TMemIniFile);
VAR
   HasAct: boolean;
   i: Integer;
begin
 if Component.Tag = DontTranslate then EXIT;

  if Component is TCustomFrame then
    for i:= 0 to Component.ComponentCount-1 do
      WriteComponent(Component.Components[i], joinParent(ParentName, Component.Name), Section, Ini);

  // If an action is assigned, then we don't write this control. We let the action to set the control's caption/hint.
  HasAct:= LightVcl.Common.VclUtils.HasAction(Component);

  if NOT HasAct
  OR (HasAct AND ParseCtrlsWithAction) then
   begin
    {Note: We don't write here TEdit.Text. Maybe we should? The idea is that in most cases, this text will be filled by the program at run time }

    WriteProperty(Component, ParentName, 'Hint'    , Section, Ini);
    WriteProperty(Component, ParentName, 'TextHint', Section, Ini);
    WriteProperty(Component, ParentName, 'Caption1', Section, Ini);  { The two label texts of a TCubicSpinEditSplit }
    WriteProperty(Component, ParentName, 'Caption2', Section, Ini);

    // Save Caption for controls, but not for TForm (form title bar may contain version info etc.)
    if NOT Component.InheritsFrom(TCustomForm)
    then WriteProperty(Component, ParentName, 'Caption', Section, Ini);

    { Composite controls }
    if Component.InheritsFrom(TCustomLabeledEdit)
    then WriteProperty(TCustomLabeledEdit(Component).EditLabel, joinParent(ParentName, Component.Name), 'Caption', Section, Ini);
   end;
end;





{-------------------------------------------------------------------------------
   Read/write strings to disk
   A "property" is a Caption, hint or text hint
-------------------------------------------------------------------------------}
procedure TTranslator.ReadProperty(Component: TComponent; CONST ParentName, PropertyType, Section: string; Ini: TMemIniFile);
VAR
  Translation: string;
  Ident: string;
begin
 if IsPublishedProp(Component, PropertyType) then
   begin
    { Find name }
    if ParentName = ''
    then Ident:=                 Component.Name+ '.'+ PropertyType
    else Ident:= ParentName+'.'+ Component.Name+ '.'+ PropertyType;

    { Read from INI }
    Translation:= Ini.ReadString(Section, Ident, '');
    Translation:= CRLFToEnter(Translation);  { Convert 'CRLF' text marker back to actual CR+LF characters }
    if Translation <> ''
    then SetStrProp(Component, PropertyType, Translation);
   end;

  // todo: else if Component is TComboBox then (Component as TComboBox).Text:= Translation;
end;


procedure TTranslator.WriteProperty(Component: TComponent; CONST ParentName, PropertyType, Section: string; Ini: TMemIniFile);
VAR PropertyValue: string;
begin
 if IsPublishedProp(Component, PropertyType) then
   begin
    PropertyValue:= GetStrProp(Component, PropertyType);

    if PropertyValue.IsEmpty
    AND DontSaveEmpty then EXIT;    //why is it still saves the hint?

    // Don't save if this is a menu separator
    if (Component is TMenuItem)
    AND (Trim(PropertyValue) = '-')
    then EXIT;

    // Don't save items marked by programmer as special (text starts with @monkeytail)
    if FirstChar(PropertyValue) = '@'
    then EXIT;

    // We cannot write the ENTER character into a INI file. We replace the enters with the CRLF string
    if Pos(CR, PropertyValue) > 0
    then PropertyValue:= EnterToCRLF(PropertyValue);

    // Remove solitary CRs and LFs
    PropertyValue:= ReplaceLonellyCR(PropertyValue, '');
    PropertyValue:= ReplaceLonellyLF(PropertyValue, '');

    // Remove accelerators
    if SameStr(PropertyType, 'Caption')
    then PropertyValue:= ReplaceString(PropertyValue, '&', '');

    { Finally write to INI }
    VAR Ident: string;
    if ParentName <> ''
    then Ident:= ParentName + '.' + Component.Name + '.' + PropertyType
    else Ident:= Component.Name + '.' + PropertyType;
    if NOT hasTextToKeep(Ini, Section, Ident)
    then Ini.WriteString(Section, Ident, PropertyValue);
   end;

  // todo: else if Component is TComboBox then  PropertyValue:= (Component as TComboBox).Text;
end;










{---------------------------------------------------------------------------
   UTILS
---------------------------------------------------------------------------}
function TTranslator.GetLangFolder: string;
begin
  Result:= FAppData.AppFolder + 'Lang\';
end;


{ For a form that is not created with AppData.CreateForm, which translates by itself.
  Call it as the first line of FormCreate, so it cannot overwrite a text that the form sets itself.
  Does nothing in a program without translator. A unit of a package below TAppData can call it too. }
procedure TranslateForm(Form: TForm);
begin
  if TTranslator.Main <> NIL
  then TTranslator.Main.LoadTranslation(Form);
end;


{ Translates a text that is in the source code: trs('Settings'). The translation comes from the section [Texts] of the language file.
  Returns s when it has no translation, and in a program without translator. Main thread only. }
function trs(CONST s: string): string;
begin
  if TTranslator.Main = NIL
  then Result:= s
  else Result:= TTranslator.Main.Text(s);
end;



// Read and write the last used language, in the [Translator] section of the application's own INI file.
function TTranslator.ReadString(CONST Identifier, DefaultVal: string): string;
begin
  VAR IniFile:= TIniFileApp.Create(FAppData.AppName, FAppData.IniFile);
  TRY
    Result:= IniFile.ReadString('Translator', Identifier, DefaultVal);
  FINALLY
    FreeAndNil(IniFile);
  END;
end;

procedure TTranslator.WriteString(CONST Identifier, s: string);
begin
  VAR IniFile:= TIniFileApp.Create(FAppData.AppName, FAppData.IniFile);
  TRY
    IniFile.WriteString('Translator', Identifier, s)
  FINALLY
    FreeAndNil(IniFile);
  END;
end;



end.
