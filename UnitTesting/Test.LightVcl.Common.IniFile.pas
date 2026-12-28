unit Test.LightVcl.Common.IniFile;

{=============================================================================================================
   Unit tests for LightVcl.Common.IniFile.pas
   Tests INI file reading/writing for VCL controls and form state persistence.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.IOUtils, System.UITypes,
  Vcl.Forms, Vcl.Controls, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.ComCtrls,
  Vcl.Graphics, Vcl.Dialogs, Vcl.ActnList, Vcl.Menus,
  LightCore.IO,
  LightVcl.Common.IniFile;

type
  [TestFixture]
  TTestIniFileApp = class
  private
    FRunFolder: string;
    FTestIniPath: string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    { Constructor tests }
    [Test]
    procedure Test_Create_EmptySectionName_ShouldRaise;

    [Test]
    procedure Test_Create_ValidSectionName;

    [Test]
    procedure Test_Create_WithForcedName;

    { SaveForm tests }
    [Test]
    procedure Test_SaveForm_NilForm_ShouldRaise;

    [Test]
    procedure Test_SaveForm_AutoStateNone_ShouldRaise;

    { LoadForm tests }
    [Test]
    procedure Test_LoadForm_NilForm_ShouldRaise;

    [Test]
    procedure Test_LoadForm_AutoStateNone_ShouldRaise;

    { WriteGroup tests }
    [Test]
    procedure Test_WriteGroup_NilControl_ShouldRaise;

    { ReadGroup tests }
    [Test]
    procedure Test_ReadGroup_NilControl_ShouldRaise;

    { IsSupported tests }
    [Test]
    procedure Test_IsSupported_TCheckBox;

    [Test]
    procedure Test_IsSupported_TRadioButton;

    [Test]
    procedure Test_IsSupported_TEdit;

    [Test]
    procedure Test_IsSupported_TComboBox;

    [Test]
    procedure Test_IsSupported_TTrackBar;

    [Test]
    procedure Test_IsSupported_TSplitter;

    [Test]
    procedure Test_IsSupported_TLabel_NotSupported;

    [Test]
    procedure Test_IsSupported_TButton_NotSupported;

    { WriteComp/ReadComp tests }
    [Test]
    procedure Test_WriteComp_NoName_ShouldRaise;

    [Test]
    procedure Test_ReadComp_NoName_ShouldRaise;

    [Test]
    procedure Test_WriteReadComp_CheckBox;

    [Test]
    procedure Test_WriteReadComp_RadioButton;

    [Test]
    procedure Test_WriteReadComp_Edit;

    [Test]
    procedure Test_WriteReadComp_SpinEdit;

    [Test]
    procedure Test_WriteReadComp_TrackBar;

    [Test]
    procedure Test_WriteReadComp_RadioGroup;

    { The page/line 1 of 3 is active, then the saved index is read. An index past the end (INI file of an older version) must change nothing.
      For the two combo boxes, Windows 11 itself ignores an index past the end: there the cases "past end" pass also without the check in ReadComp }
    [Test]
    [TestCase('Valid',        '2,2')]
    [TestCase('First',        '0,0')]
    [TestCase('Nothing',      '-1,-1')]
    [TestCase('One past end', '3,1')]
    [TestCase('Far past end', '7,1')]
    procedure Test_ReadComp_PageControl(Saved, Expected: Integer);

    [Test]
    [TestCase('Valid',        '2,2')]
    [TestCase('First',        '0,0')]
    [TestCase('Nothing',      '-1,-1')]
    [TestCase('One past end', '3,1')]
    [TestCase('Far past end', '7,1')]
    procedure Test_ReadComp_ComboBox(Saved, Expected: Integer);

    [Test]
    [TestCase('Valid',        '2,2')]
    [TestCase('First',        '0,0')]
    [TestCase('Nothing',      '-1,-1')]
    [TestCase('One past end', '3,1')]
    [TestCase('Far past end', '7,1')]
    procedure Test_ReadComp_FilterComboBox(Saved, Expected: Integer);

    [Test]
    procedure Test_ReadComp_RadioButton_TabStop_NamesTheForm;

    { Font tests }
    [Test]
    procedure Test_WriteFont_EmptyIdent_ShouldRaise;

    [Test]
    procedure Test_WriteFont_NilFont_ShouldRaise;

    [Test]
    procedure Test_ReadFont_EmptyIdent_ShouldRaise;

    [Test]
    procedure Test_ReadFont_NilFont_ShouldRaise;

    [Test]
    procedure Test_WriteReadFont;

    { Color tests }
    [Test]
    procedure Test_WriteColor_EmptyIdent_ShouldRaise;

    [Test]
    procedure Test_ReadColor_EmptyIdent_ShouldRaise;

    [Test]
    procedure Test_WriteReadColor;

    { Form WindowState round-trip tests }
    [Test]
    procedure Test_SaveForm_Minimized_PersistsNormalNotMinimized;

    [Test]
    procedure Test_SaveForm_Maximized_PersistsMaximized;

    { The normal place of a form (at 96 PPI). Hidden: the form was enlarged on the screen and is hidden now, as in the tray. The negative place is on a monitor at the left of the main one }
    [Test]
    [TestCase('Normal',                   '0,False,120,100,900,600')]
    [TestCase('Enlarged',                 '2,False,120,100,900,600')]
    [TestCase('Minimized',                '1,False,120,100,900,600')]
    [TestCase('Enlarged, hidden',         '2,True,120,100,900,600')]
    [TestCase('Normal, negative',         '0,False,-1500,-200,900,600')]
    [TestCase('Enlarged hidden negative', '2,True,-1500,-200,900,600')]
    procedure Test_SaveForm_NormalPlace(State: Integer; Hidden: Boolean; Left, Top, Width, Height: Integer);
    [Test]
    procedure Test_WriteCtrlPos_ChildControl;
    [Test]
    procedure Test_LoadForm_LegacyMinimizedValue_RestoresNormal;

    [Test]
    procedure Test_LoadForm_CorruptValue_RestoresNormal;

    [Test]
    procedure Test_LoadForm_MaximizedValue_RestoresMaximized;

    { Splitter: the size of the panel beside it. The cases are the ordinals of TAlign: alTop 1, alBottom 2, alLeft 3, alRight 4 }
    [Test]
    [TestCase('Top',    '1')]
    [TestCase('Bottom', '2')]
    [TestCase('Left',   '3')]
    [TestCase('Right',  '4')]
    procedure Test_Splitter_RestoresPanelSize(AlignOrd: Integer);

    [Test]
    procedure Test_Splitter_OldIniFile_KeepsDesignSize;

    [Test]
    procedure Test_Splitter_CollapsedPanel_KeepsLastSavedSize;
    [Test]
    procedure Test_Splitter_NoWindowYet_KeepsOrderOfPanels;
    [Test]
    procedure Test_Splitter_NoWindowYet_TwoSplitters;
    [Test]
    [TestCase('Normal',    '0,1000')]
    [TestCase('Maximized', '2,500')]
    procedure Test_Splitter_LoadForm_LargeForm_RestoresPanelSize(WindowState, FormWidth: Integer);

    { Size of a form that the user cannot resize. The INI file is in the format of a program without the key PPI }
    [Test]
    procedure Test_LoadForm_OldIniFile_SingleBorder_KeepsDesignSize;

    [Test]
    procedure Test_LoadForm_OldIniFile_Sizeable_LoadsAll;

    { Scale of the monitor }
    [Test]
    procedure Test_SaveForm_WritesTheMonitorScale;
    [Test]
    procedure Test_LoadForm_OtherScale_KeepsPlace;

    { AsString tests }
    [Test]
    procedure Test_AsString_FileNotExists_ShouldRaise;
  end;

implementation

uses
  Winapi.Windows,
  Vcl.Samples.Spin, Vcl.FileCtrl,
  LightCore.AppData,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclIniFileApp';


{ The test INI lives in <temp>\TestVclIniFileApp_<GUID>\ (Test.RunFolder), deleted in TearDown }
procedure TTestIniFileApp.Setup;
begin
  FRunFolder:= NewRunFolder(RunPrefix);
  FTestIniPath:= FRunFolder + 'TestIniFile.ini';
end;


procedure TTestIniFileApp.TearDown;
begin
  DeleteRunFolder(FRunFolder, RunPrefix);
  FRunFolder:= '';
end;


{ Constructor tests }

procedure TTestIniFileApp.Test_Create_EmptySectionName_ShouldRaise;
begin
  Assert.WillRaise(
    procedure
    begin
      TIniFileApp.Create('').Free;
    end,
    Exception);
end;


procedure TTestIniFileApp.Test_Create_ValidSectionName;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.IsNotNull(Ini);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_Create_WithForcedName;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Ini.WriteString('TestSection', 'TestKey', 'TestValue');
    Assert.IsTrue(FileExists(FTestIniPath), 'INI file should be created at forced path');
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ SaveForm tests }

procedure TTestIniFileApp.Test_SaveForm_NilForm_ShouldRaise;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.SaveForm(NIL);
      end,
      Exception);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_SaveForm_AutoStateNone_ShouldRaise;
VAR
  Ini: TIniFileApp;
  Form: TForm;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name:= 'TestForm';
    Assert.WillRaise(
      procedure
      begin
        Ini.SaveForm(Form, asNone);
      end,
      Exception);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ LoadForm tests }

procedure TTestIniFileApp.Test_LoadForm_NilForm_ShouldRaise;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.LoadForm(NIL);
      end,
      Exception);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_LoadForm_AutoStateNone_ShouldRaise;
VAR
  Ini: TIniFileApp;
  Form: TForm;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name:= 'TestForm';
    Assert.WillRaise(
      procedure
      begin
        Ini.LoadForm(Form, asNone);
      end,
      Exception);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ WriteGroup tests }

procedure TTestIniFileApp.Test_WriteGroup_NilControl_ShouldRaise;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.WriteGroup(NIL);
      end,
      Exception);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ ReadGroup tests }

procedure TTestIniFileApp.Test_ReadGroup_NilControl_ShouldRaise;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.ReadGroup(NIL);
      end,
      Exception);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ IsSupported tests }

procedure TTestIniFileApp.Test_IsSupported_TCheckBox;
VAR
  Ini: TIniFileApp;
  CheckBox: TCheckBox;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    CheckBox:= TCheckBox.Create(Form);
    CheckBox.Parent:= Form;
    Assert.IsTrue(Ini.IsSupported(CheckBox));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_IsSupported_TRadioButton;
VAR
  Ini: TIniFileApp;
  RadioButton: TRadioButton;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    RadioButton:= TRadioButton.Create(Form);
    RadioButton.Parent:= Form;
    Assert.IsTrue(Ini.IsSupported(RadioButton));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_IsSupported_TEdit;
VAR
  Ini: TIniFileApp;
  Edit: TEdit;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Edit:= TEdit.Create(Form);
    Edit.Parent:= Form;
    Assert.IsTrue(Ini.IsSupported(Edit));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_IsSupported_TComboBox;
VAR
  Ini: TIniFileApp;
  ComboBox: TComboBox;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    ComboBox:= TComboBox.Create(Form);
    ComboBox.Parent:= Form;
    Assert.IsTrue(Ini.IsSupported(ComboBox));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_IsSupported_TTrackBar;
VAR
  Ini: TIniFileApp;
  TrackBar: TTrackBar;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    TrackBar:= TTrackBar.Create(Form);
    TrackBar.Parent:= Form;
    Assert.IsTrue(Ini.IsSupported(TrackBar));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_IsSupported_TSplitter;
VAR
  Ini: TIniFileApp;
  Splitter: TSplitter;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Splitter:= TSplitter.Create(Form);
    Splitter.Parent:= Form;
    Assert.IsTrue(Ini.IsSupported(Splitter));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_IsSupported_TLabel_NotSupported;
VAR
  Ini: TIniFileApp;
  Lbl: TLabel;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Lbl:= TLabel.Create(Form);
    Lbl.Parent:= Form;
    Assert.IsFalse(Ini.IsSupported(Lbl), 'TLabel should not be supported');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_IsSupported_TButton_NotSupported;
VAR
  Ini: TIniFileApp;
  Btn: TButton;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Btn:= TButton.Create(Form);
    Btn.Parent:= Form;
    Assert.IsFalse(Ini.IsSupported(Btn), 'TButton should not be supported');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ WriteComp/ReadComp tests }

procedure TTestIniFileApp.Test_WriteComp_NoName_ShouldRaise;
VAR
  Ini: TIniFileApp;
  CheckBox: TCheckBox;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    CheckBox:= TCheckBox.Create(Form);
    CheckBox.Parent:= Form;
    { CheckBox.Name is empty }
    Assert.WillRaise(
      procedure
      begin
        Ini.WriteComp(CheckBox);
      end,
      Exception);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_ReadComp_NoName_ShouldRaise;
VAR
  Ini: TIniFileApp;
  CheckBox: TCheckBox;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    CheckBox:= TCheckBox.Create(Form);
    CheckBox.Parent:= Form;
    { CheckBox.Name is empty }
    Assert.WillRaise(
      procedure
      begin
        Ini.ReadComp(CheckBox);
      end,
      Exception);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteReadComp_CheckBox;
VAR
  Ini: TIniFileApp;
  CheckBox: TCheckBox;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    CheckBox:= TCheckBox.Create(Form);
    CheckBox.Name:= 'TestCheckBox';
    CheckBox.Parent:= Form;

    { Write checked state }
    CheckBox.Checked:= TRUE;
    Ini.WriteComp(CheckBox);

    { Change state and read back }
    CheckBox.Checked:= FALSE;
    Ini.ReadComp(CheckBox);

    Assert.IsTrue(CheckBox.Checked, 'CheckBox should be checked after reading from INI');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteReadComp_RadioButton;
VAR
  Ini: TIniFileApp;
  RadioButton: TRadioButton;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    RadioButton:= TRadioButton.Create(Form);
    RadioButton.Name:= 'TestRadio';
    RadioButton.Parent:= Form;
    RadioButton.TabStop:= FALSE;

    { Write checked state }
    RadioButton.Checked:= TRUE;
    Ini.WriteComp(RadioButton);

    { Change state and read back }
    RadioButton.Checked:= FALSE;
    Ini.ReadComp(RadioButton);

    Assert.IsTrue(RadioButton.Checked, 'RadioButton should be checked after reading from INI');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteReadComp_Edit;
VAR
  Ini: TIniFileApp;
  Edit: TEdit;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Edit:= TEdit.Create(Form);
    Edit.Name:= 'TestEdit';
    Edit.Parent:= Form;

    { Write text }
    Edit.Text:= 'TestValue123';
    Ini.WriteComp(Edit);

    { Change and read back }
    Edit.Text:= '';
    Ini.ReadComp(Edit);

    Assert.AreEqual('TestValue123', Edit.Text);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteReadComp_SpinEdit;
VAR
  Ini: TIniFileApp;
  SpinEdit: TSpinEdit;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    SpinEdit:= TSpinEdit.Create(Form);
    SpinEdit.Name:= 'TestSpinEdit';
    SpinEdit.Parent:= Form;

    { Write value }
    SpinEdit.Value:= 42;
    Ini.WriteComp(SpinEdit);

    { Change and read back }
    SpinEdit.Value:= 0;
    Ini.ReadComp(SpinEdit);

    Assert.AreEqual(42, SpinEdit.Value);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteReadComp_TrackBar;
VAR
  Ini: TIniFileApp;
  TrackBar: TTrackBar;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    TrackBar:= TTrackBar.Create(Form);
    TrackBar.Name:= 'TestTrackBar';
    TrackBar.Parent:= Form;
    TrackBar.Max:= 100;

    { Write position }
    TrackBar.Position:= 75;
    Ini.WriteComp(TrackBar);

    { Change and read back }
    TrackBar.Position:= 0;
    Ini.ReadComp(TrackBar);

    Assert.AreEqual(75, TrackBar.Position);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteReadComp_RadioGroup;
VAR
  Ini: TIniFileApp;
  RadioGroup: TRadioGroup;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    RadioGroup:= TRadioGroup.Create(Form);
    RadioGroup.Name:= 'TestRadioGroup';
    RadioGroup.Parent:= Form;
    RadioGroup.Items.Add('Option 1');
    RadioGroup.Items.Add('Option 2');
    RadioGroup.Items.Add('Option 3');

    { Write selected index }
    RadioGroup.ItemIndex:= 2;
    Ini.WriteComp(RadioGroup);

    { Change and read back }
    RadioGroup.ItemIndex:= 0;
    Ini.ReadComp(RadioGroup);

    Assert.AreEqual(2, RadioGroup.ItemIndex);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_ReadComp_PageControl(Saved, Expected: Integer);
VAR
  Ini: TIniFileApp;
  Pages: TPageControl;
  Sheet: TTabSheet;
  Form: TForm;
  i: Integer;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Pages:= TPageControl.Create(Form);
    Pages.Name:= 'TestPages';
    Pages.Parent:= Form;
    for i:= 1 to 3 do
      begin
        Sheet:= TTabSheet.Create(Form);
        Sheet.PageControl:= Pages;
      end;
    Pages.ActivePageIndex:= 1;

    Ini.WriteInteger('TestForm', 'TestPages', Saved);
    Ini.ReadComp(Pages);

    Assert.AreEqual(Expected, Pages.ActivePageIndex);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_ReadComp_ComboBox(Saved, Expected: Integer);
VAR
  Ini: TIniFileApp;
  Combo: TComboBox;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Combo:= TComboBox.Create(Form);
    Combo.Name:= 'TestCombo';
    Combo.Parent:= Form;
    Combo.Style:= csDropDownList;
    Combo.Items.Add('Line 0');
    Combo.Items.Add('Line 1');
    Combo.Items.Add('Line 2');
    Combo.ItemIndex:= 1;

    Ini.WriteInteger('TestForm', 'TestCombo', Saved);
    Ini.ReadComp(Combo);

    Assert.AreEqual(Expected, Combo.ItemIndex);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_ReadComp_FilterComboBox(Saved, Expected: Integer);
VAR
  Ini: TIniFileApp;
  Combo: TFilterComboBox;
  Form: TForm;
begin
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Combo:= TFilterComboBox.Create(Form);
    Combo.Name:= 'TestFilterCombo';
    Combo.Parent:= Form;
    Combo.Filter:= 'Text|*.txt|Pascal|*.pas|Forms|*.dfm';
    Combo.HandleNeeded;                    { TFilterComboBox fills its list when it gets its window. Form is never shown }
    Assert.AreEqual(3, Combo.Items.Count, 'Precondition: three filters');
    Combo.ItemIndex:= 1;

    Ini.WriteInteger('TestForm', 'TestFilterCombo', Saved);
    Ini.ReadComp(Combo);

    Assert.AreEqual(Expected, Combo.ItemIndex);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ The radio button sits directly on the form, so its Parent has no Parent: the error text must come from the Owner }
procedure TTestIniFileApp.Test_ReadComp_RadioButton_TabStop_NamesTheForm;
VAR
  Ini: TIniFileApp;
  RadioButton: TRadioButton;
  Form: TForm;
  Raised: string;
begin
  Raised:= 'nothing';
  Form:= TForm.CreateNew(NIL);
  Form.Name:= 'TestForm';
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    RadioButton:= TRadioButton.Create(Form);
    RadioButton.Name:= 'TestRadio';
    RadioButton.Parent:= Form;
    RadioButton.TabStop:= TRUE;
    Ini.WriteBool('TestForm', 'TestRadio', TRUE);

    TRY
      Ini.ReadComp(RadioButton);
    except
      on E: Exception do Raised:= E.ClassName + ': ' + E.Message;
    END;

    Assert.AreEqual('Exception: TabStop should not be true for TestRadio on TestForm', Raised);
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ Font tests }

procedure TTestIniFileApp.Test_WriteFont_EmptyIdent_ShouldRaise;
VAR
  Ini: TIniFileApp;
  Font: TFont;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  Font:= TFont.Create;
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.Write('', Font);
      end,
      Exception);
  FINALLY
    FreeAndNil(Font);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteFont_NilFont_ShouldRaise;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.Write('TestFont', NIL);
      end,
      Exception);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_ReadFont_EmptyIdent_ShouldRaise;
VAR
  Ini: TIniFileApp;
  Font: TFont;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  Font:= TFont.Create;
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.Read('', Font);
      end,
      Exception);
  FINALLY
    FreeAndNil(Font);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_ReadFont_NilFont_ShouldRaise;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.Read('TestFont', NIL);
      end,
      Exception);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteReadFont;
VAR
  Ini: TIniFileApp;
  WriteFont, ReadFont: TFont;
  Success: Boolean;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  WriteFont:= TFont.Create;
  ReadFont:= TFont.Create;
  TRY
    { Set font properties }
    WriteFont.Name:= 'Courier New';
    WriteFont.Size:= 14;
    WriteFont.Color:= clRed;
    WriteFont.Style:= [fsBold, fsItalic];

    { Write font }
    Ini.Write('TestFont', WriteFont);

    { Read font back }
    Success:= Ini.Read('TestFont', ReadFont);

    Assert.IsTrue(Success, 'Read should return True');
    Assert.AreEqual('Courier New', ReadFont.Name);
    Assert.AreEqual(14, ReadFont.Size);
    Assert.AreEqual(Integer(clRed), Integer(ReadFont.Color));
    Assert.IsTrue(fsBold in ReadFont.Style, 'Font should be bold');
    Assert.IsTrue(fsItalic in ReadFont.Style, 'Font should be italic');
  FINALLY
    FreeAndNil(ReadFont);
    FreeAndNil(WriteFont);
    FreeAndNil(Ini);
  END;
end;


{ Color tests }

procedure TTestIniFileApp.Test_WriteColor_EmptyIdent_ShouldRaise;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.WriteColor('', clRed);
      end,
      Exception);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_ReadColor_EmptyIdent_ShouldRaise;
VAR
  Ini: TIniFileApp;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Assert.WillRaise(
      procedure
      begin
        Ini.ReadColor('', clBlack);
      end,
      Exception);
  FINALLY
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_WriteReadColor;
VAR
  Ini: TIniFileApp;
  ReadColor: TColor;
begin
  Ini:= TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    { Write color }
    Ini.WriteColor('TestColor', clNavy);

    { Read color back }
    ReadColor:= Ini.ReadColor('TestColor', clBlack);

    Assert.AreEqual(Integer(clNavy), Integer(ReadColor));
  FINALLY
    FreeAndNil(Ini);
  END;
end;


{ Form WindowState round-trip tests

  A form saved while minimized used to persist WindowState=wsMinimized, so the next run restored the
  application minimized - it looked like it had not started at all. And the load side used to cast
  whatever integer the INI held straight into TWindowState.
  The forms below are never shown, so they have no window handle: SetWindowState then only stores the
  value in FWindowState (Vcl.Forms.pas:7477-7491), which is exactly what these tests read back.

  NOT COVERED, deliberately: with no handle, StateToPersist takes its `NOT HandleAllocated` exit, so the
  GetWindowPlacement / WPF_RESTORETOMAXIMIZED branch never runs in any test. Reaching it needs a window
  that was really maximized and then really minimized, which a headless test cannot set up without
  showing a window and stealing the keyboard focus. A defect in that branch would pass this whole suite;
  its worst case is a form that reloads normal instead of maximized, because every failure path there
  falls back to wsNormal. }

procedure TTestIniFileApp.Test_SaveForm_Minimized_PersistsNormalNotMinimized;
VAR
  Ini   : TIniFileApp;
  Form  : TForm;
  Stored: Integer;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name       := 'TestFormMinimized';
    Form.WindowState:= wsMinimized;

    Ini.SaveForm(Form, asPosOnly);

    Stored:= Ini.ReadInteger(Form.Name, 'WindowState', -1);
    Assert.AreEqual(Integer(Ord(wsNormal)), Stored, 'A form saved while minimized must never persist wsMinimized - the next run would come up invisible');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ Guards the 2026-06-10 fix (state captured BEFORE unmaximizing) against the minimized fix above. }
procedure TTestIniFileApp.Test_SaveForm_Maximized_PersistsMaximized;
VAR
  Ini   : TIniFileApp;
  Form  : TForm;
  Stored: Integer;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name       := 'TestFormMaximized';
    Form.WindowState:= wsMaximized;

    Ini.SaveForm(Form, asPosOnly);

    Stored:= Ini.ReadInteger(Form.Name, 'WindowState', -1);
    Assert.AreEqual(Integer(Ord(wsMaximized)), Stored, 'A maximized form must still come back maximized');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


TYPE
  { Gives the test access to the protected writeCtrlPos }
  TIniFileAccess = class(TIniFileApp);


{ Nothing is shown on the screen. For the hidden enlarged form the test does what Windows does when it enlarges a window: the state, then the place of the whole monitor.
  GetWindowPlacement before it makes Windows remember the normal place, as a real enlarge does }
procedure TTestIniFileApp.Test_SaveForm_NormalPlace(State: Integer; Hidden: Boolean; Left, Top, Width, Height: Integer);
VAR
  Ini: TIniFileApp;
  Form: TForm;
  Placement: TWindowPlacement;

  procedure check(CONST Key: string; Expected: Integer);
  begin
    Assert.AreEqual(Expected, Ini.ReadInteger('TestForm', Key, MaxInt), Key);
  end;

begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name:= 'TestForm';
    Form.Position:= poDesigned;
    Form.HandleNeeded;
    Form.SetBounds(MulDiv(Left, Form.CurrentPPI, 96), MulDiv(Top, Form.CurrentPPI, 96), MulDiv(Width, Form.CurrentPPI, 96), MulDiv(Height, Form.CurrentPPI, 96));
    if Hidden then
     begin
      Placement.length:= SizeOf(Placement);
      Assert.IsTrue(GetWindowPlacement(Form.Handle, Placement), 'GetWindowPlacement');
     end;
    Form.WindowState:= TWindowState(State);
    if Hidden then
     begin
      SetWindowPos(Form.Handle, 0, -8, -8, 2000, 1100, SWP_NOZORDER OR SWP_NOACTIVATE);
      Assert.AreEqual(-8, Form.Left, 'Precondition: the form has the enlarged place');
     end;
    Assert.IsFalse(Form.Visible, 'The test shows nothing on screen');

    Ini.SaveForm(Form, asPosOnly);

    check('Left',   Left);
    check('Top',    Top);
    check('Width',  Width);
    check('Height', Height);
    if State = Ord(wsMaximized)
    then check('WindowState', Ord(wsMaximized))
    else check('WindowState', Ord(wsNormal));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ A control has no window state: its place on the parent is saved as it is }
procedure TTestIniFileApp.Test_WriteCtrlPos_ChildControl;
VAR
  Ini: TIniFileApp;
  Form: TForm;
  Panel: TPanel;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name:= 'TestForm';
    Panel:= TPanel.Create(Form);
    Panel.Name:= 'Panel1';
    Panel.Parent:= Form;
    Form.HandleNeeded;
    Panel.SetBounds(MulDiv(-20, Panel.CurrentPPI, 96), MulDiv(30, Panel.CurrentPPI, 96), MulDiv(140, Panel.CurrentPPI, 96), MulDiv(50, Panel.CurrentPPI, 96));

    TIniFileAccess(Ini).writeCtrlPos(Panel);

    Assert.AreEqual(-20, Ini.ReadInteger('TestForm', 'Panel1.Left',   MaxInt), 'Left');
    Assert.AreEqual( 30, Ini.ReadInteger('TestForm', 'Panel1.Top',    MaxInt), 'Top');
    Assert.AreEqual(140, Ini.ReadInteger('TestForm', 'Panel1.Width',  MaxInt), 'Width');
    Assert.AreEqual( 50, Ini.ReadInteger('TestForm', 'Panel1.Height', MaxInt), 'Height');
    Assert.IsFalse(Ini.ValueExists('TestForm', 'Panel1.WindowState'), 'A control has no window state');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ INI files written by earlier versions still hold wsMinimized, so the guard is needed on read too. }
procedure TTestIniFileApp.Test_LoadForm_LegacyMinimizedValue_RestoresNormal;
VAR
  Ini : TIniFileApp;
  Form: TForm;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Ini.ShowPositionWarn:= FALSE;             { CreateNew gives no design-time Position to validate }
    Form.Name:= 'TestFormLegacyMin';
    Ini.WriteInteger(Form.Name, 'Top' , 100);
    Ini.WriteInteger(Form.Name, 'Left', 100);
    Ini.WriteInteger(Form.Name, 'WindowState', Ord(wsMinimized));

    Form.WindowState:= wsMaximized;           { Start away from wsNormal so the assert proves a real write }
    Ini.LoadForm(Form, asPosOnly);

    Assert.IsTrue(Form.WindowState = wsNormal, 'A stored wsMinimized must be downgraded to wsNormal on load');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ A hand-edited or truncated INI can hold anything. The old blind cast let that value reach
  SetWindowState, which indexes ShowCommands: array[TWindowState] with it. }
procedure TTestIniFileApp.Test_LoadForm_CorruptValue_RestoresNormal;
VAR
  Ini : TIniFileApp;
  Form: TForm;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Ini.ShowPositionWarn:= FALSE;
    Form.Name:= 'TestFormCorrupt';
    Ini.WriteInteger(Form.Name, 'Top' , 100);
    Ini.WriteInteger(Form.Name, 'Left', 100);
    Ini.WriteInteger(Form.Name, 'WindowState', 99);

    Form.WindowState:= wsMaximized;
    Ini.LoadForm(Form, asPosOnly);

    Assert.IsTrue(Form.WindowState = wsNormal, 'An out-of-range WindowState must fall back to wsNormal, not enter the enumeration');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_LoadForm_MaximizedValue_RestoresMaximized;
VAR
  Ini : TIniFileApp;
  Form: TForm;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Ini.ShowPositionWarn:= FALSE;
    Form.Name:= 'TestFormMax';
    Ini.WriteInteger(Form.Name, 'Top' , 100);
    Ini.WriteInteger(Form.Name, 'Left', 100);
    Ini.WriteInteger(Form.Name, 'WindowState', Ord(wsMaximized));

    Ini.LoadForm(Form, asPosOnly);

    Assert.IsTrue(Form.WindowState = wsMaximized, 'wsMaximized must survive the round-trip');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ Splitter tests }

CONST
  DesignSize = 200;    { Panel, at 96 PPI }


{ A form that is never shown, with a panel and its splitter. The window exists, because VCL aligns the controls only in a control that has one.
  Sizes are given at 96 PPI, so that the INI file (96 PPI too) gives them back without a rounding error on every monitor }
function newSplitterForm(Align: TAlign; PanelSize: Integer; OUT Panel: TPanel; OUT Splitter: TSplitter): TForm;
begin
  Result:= TForm.CreateNew(NIL);
  Result.Name:= 'TestForm';
  Result.HandleNeeded;
  Result.ClientWidth := MulDiv(700, Result.CurrentPPI, 96);
  Result.ClientHeight:= MulDiv(600, Result.CurrentPPI, 96);

  Panel:= TPanel.Create(Result);
  Panel.Parent:= Result;
  Panel.Align := Align;
  if Align in [alLeft, alRight]
  then Panel.Width := MulDiv(PanelSize, Result.CurrentPPI, 96)
  else Panel.Height:= MulDiv(PanelSize, Result.CurrentPPI, 96);

  Splitter:= TSplitter.Create(Result);
  Splitter.Name:= 'Splitter';
  case Align of                                    { On the inner side of the panel, before it gets its Align }
    alLeft  : Splitter.Left:= Panel.Width + 1;
    alRight : Splitter.Left:= Panel.Left - Splitter.Width - 1;
    alTop   : Splitter.Top := Panel.Height + 1;
    alBottom: Splitter.Top := Panel.Top - Splitter.Height - 1;
  end;
  Splitter.Parent:= Result;
  Splitter.Align := Align;
end;


{ The size of the panel at 96 PPI }
function sizeOf96(Panel: TPanel): Integer;
begin
  if Panel.Align in [alLeft, alRight]
  then Result:= MulDiv(Panel.Width,  96, Panel.CurrentPPI)
  else Result:= MulDiv(Panel.Height, 96, Panel.CurrentPPI);
end;


procedure TTestIniFileApp.Test_Splitter_RestoresPanelSize(AlignOrd: Integer);
VAR
  Ini: TIniFileApp;
  Form: TForm;
  Panel: TPanel;
  Splitter: TSplitter;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= NIL;
  TRY
    { The user made the panel larger, then closed the program }
    Form:= newSplitterForm(TAlign(AlignOrd), 300, Panel, Splitter);
    Ini.WriteComp(Splitter);
    FreeAndNil(Form);

    { The next start: the panel has its design size }
    Form:= newSplitterForm(TAlign(AlignOrd), DesignSize, Panel, Splitter);
    Assert.AreEqual(DesignSize, sizeOf96(Panel), 'Precondition');
    Ini.ReadComp(Splitter);
    Assert.AreEqual(300, sizeOf96(Panel), 'The panel gets the size it had');

    { The splitter lies on the inner edge of the panel, and the panel on the edge of the form }
    case TAlign(AlignOrd) of
      alLeft  : begin Assert.AreEqual(0, Panel.Left);  Assert.AreEqual(Panel.Width,  Splitter.Left); end;
      alTop   : begin Assert.AreEqual(0, Panel.Top);   Assert.AreEqual(Panel.Height, Splitter.Top);  end;
      alRight : begin Assert.AreEqual(Form.ClientWidth,  Panel.Left + Panel.Width);  Assert.AreEqual(Panel.Left, Splitter.Left + Splitter.Width); end;
      alBottom: begin Assert.AreEqual(Form.ClientHeight, Panel.Top  + Panel.Height); Assert.AreEqual(Panel.Top,  Splitter.Top  + Splitter.Height); end;
    end;
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ An INI file without the size of the panel holds only the position of the splitter }
procedure TTestIniFileApp.Test_Splitter_OldIniFile_KeepsDesignSize;
VAR
  Ini: TIniFileApp;
  Form: TForm;
  Panel, Second: TPanel;
  Splitter: TSplitter;
begin
  TFile.WriteAllText(FTestIniPath, '[TestForm]'#13#10'Splitter=500'#13#10);
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= newSplitterForm(alLeft, DesignSize, Panel, Splitter);
  TRY
    Second:= TPanel.Create(Form);
    Second.Width := 50;
    Second.Left  := Splitter.Left + Splitter.Width + 1;
    Second.Parent:= Form;
    Second.Align := alLeft;
    Ini.ReadComp(Splitter);
    Assert.AreEqual(DesignSize, sizeOf96(Panel));
    Assert.AreEqual(Panel.Width, Splitter.Left, 'The splitter stays beside its panel');
    Assert.AreEqual(Splitter.Left + Splitter.Width, Second.Left, 'The second panel stays after the splitter');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ A panel dragged shut comes back with the last size it had while it was open }
procedure TTestIniFileApp.Test_Splitter_CollapsedPanel_KeepsLastSavedSize;
VAR
  Ini: TIniFileApp;
  Form: TForm;
  Panel: TPanel;
  Splitter: TSplitter;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= NIL;
  TRY
    Form:= newSplitterForm(alLeft, 300, Panel, Splitter);
    Ini.WriteComp(Splitter);
    Panel.Width:= 0;
    Ini.WriteComp(Splitter);
    FreeAndNil(Form);

    Form:= newSplitterForm(alLeft, DesignSize, Panel, Splitter);
    Ini.ReadComp(Splitter);
    Assert.AreEqual(300, sizeOf96(Panel));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ Two panels side by side, on a form that has no window yet. When the window is made, VCL places the controls in the order of their Left }
procedure TTestIniFileApp.Test_Splitter_NoWindowYet_KeepsOrderOfPanels;
VAR
  Ini: TIniFileApp;
  Form: TForm;
  Panel, Second: TPanel;
  Splitter: TSplitter;
begin
  TFile.WriteAllText(FTestIniPath, '[TestForm]'#13#10'Splitter=300'#13#10'Splitter.PanelSize=300'#13#10);
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name:= 'TestForm';
    Form.Width:= MulDiv(900, Form.CurrentPPI, 96);
    Panel:= TPanel.Create(Form);
    Panel.SetBounds(0, 0, 200, 100);
    Panel.Align:= alLeft;
    Panel.Parent:= Form;
    Splitter:= TSplitter.Create(Form);
    Splitter.Name:= 'Splitter';
    Splitter.Align:= alLeft;
    Splitter.SetBounds(200, 0, 5, 100);
    Splitter.Parent:= Form;
    Second:= TPanel.Create(Form);
    Second.SetBounds(205, 0, 50, 100);
    Second.Align:= alLeft;
    Second.Parent:= Form;
    Assert.IsFalse(Form.HandleAllocated, 'Precondition: no window yet');

    Ini.ReadComp(Splitter);
    Form.HandleNeeded;
    Form.Realign;

    Assert.AreEqual(300, sizeOf96(Panel), 'The panel gets the size it had');
    Assert.AreEqual(Panel.Width, Splitter.Left, 'The splitter lies beside its panel');
    Assert.AreEqual(Splitter.Left + Splitter.Width, Second.Left, 'The second panel lies after the splitter');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ Two panels, each with its splitter, on the same side of a form that has no window yet. The first panel grows over the second one, and VCL aligns nothing until the window is made }
procedure TTestIniFileApp.Test_Splitter_NoWindowYet_TwoSplitters;
VAR
  Ini: TIniFileApp;
  Form: TForm;
  Panel1, Panel2: TPanel;
  Splitter1, Splitter2: TSplitter;

  procedure place(Ctrl: TControl; Left, Width: Integer);
  begin
    Ctrl.SetBounds(Left, 0, Width, 100);
    Ctrl.Align := alLeft;
    Ctrl.Parent:= Form;
  end;

begin
  TFile.WriteAllText(FTestIniPath, '[TestForm]'#13#10'Splitter1=500'#13#10'Splitter1.PanelSize=500'#13#10'Splitter2=655'#13#10'Splitter2.PanelSize=150'#13#10);
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name := 'TestForm';
    Form.Width:= MulDiv(900, Form.CurrentPPI, 96);
    Panel1   := TPanel.Create(Form);     place(Panel1,      0, 200);
    Splitter1:= TSplitter.Create(Form);  place(Splitter1, 200,   5);
    Panel2   := TPanel.Create(Form);     place(Panel2,    205, 200);
    Splitter2:= TSplitter.Create(Form);  place(Splitter2, 405,   5);
    Splitter1.Name:= 'Splitter1';
    Splitter2.Name:= 'Splitter2';
    Assert.IsFalse(Form.HandleAllocated, 'Precondition: no window yet');

    Ini.ReadComp(Splitter1);
    Ini.ReadComp(Splitter2);
    Form.HandleNeeded;
    Form.Realign;

    Assert.AreEqual(500, sizeOf96(Panel1), 'Panel1 gets the size it had');
    Assert.AreEqual(150, sizeOf96(Panel2), 'Panel2 gets the size it had');
    Assert.AreEqual(Panel1.Width, Splitter1.Left, 'Splitter1 lies beside Panel1');
    Assert.AreEqual(Splitter1.Left + Splitter1.Width, Panel2.Left, 'Panel2 lies after Splitter1');
    Assert.AreEqual(Panel2.Left + Panel2.Width, Splitter2.Left, 'Splitter2 lies beside Panel2');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ The panel is larger than the design size of the form (700). In a normal form the saved size of the form makes room for it, so the form must be read before the splitter.
  In a maximized form the screen makes room for it }
procedure TTestIniFileApp.Test_Splitter_LoadForm_LargeForm_RestoresPanelSize(WindowState, FormWidth: Integer);
VAR
  Ini: TIniFileApp;
  Form: TForm;
  Panel: TPanel;
  Splitter: TSplitter;
begin
  TFile.WriteAllText(FTestIniPath, '[TestForm]'#13#10'WindowState='+ IntToStr(WindowState)+ #13#10'Top=0'#13#10'Left=0'#13#10'Width='+ IntToStr(FormWidth)+
    #13#10'Height=400'#13#10'PPI=96'#13#10'Splitter=800'#13#10'Splitter.PanelSize=800'#13#10);
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= newSplitterForm(alLeft, DesignSize, Panel, Splitter);
  TRY
    Form.Position:= poDesigned;
    Ini.LoadForm(Form, asFull);
    Assert.IsFalse(Form.Visible, 'The test shows nothing on screen');
    Assert.AreEqual(800, sizeOf96(Panel));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ Form size and monitor scale }

CONST
  { The settings file of a program built before the key PPI existed }
  OldFormIni = '[TestForm]'#13#10'WindowState=0'#13#10'Top=60'#13#10'Left=80'#13#10'Width=500'#13#10'Height=400'#13#10;


procedure TTestIniFileApp.Test_LoadForm_OldIniFile_SingleBorder_KeepsDesignSize;
VAR
  Ini: TIniFileApp;
  Form: TForm;
begin
  TFile.WriteAllText(FTestIniPath, OldFormIni);
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name:= 'TestForm';
    Form.Position:= poDesigned;
    Form.BorderStyle:= bsSingle;
    Form.Width := 640;
    Form.Height:= 480;
    Ini.LoadForm(Form, asPosOnly);
    Assert.AreEqual(640, Form.Width,  'Width');
    Assert.AreEqual(480, Form.Height, 'Height');
    Assert.AreEqual(MulDiv(80, Form.CurrentPPI, 96), Form.Left, 'The position is still loaded: Left');
    Assert.AreEqual(MulDiv(60, Form.CurrentPPI, 96), Form.Top,  'The position is still loaded: Top');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_LoadForm_OldIniFile_Sizeable_LoadsAll;
VAR
  Ini: TIniFileApp;
  Form: TForm;
begin
  TFile.WriteAllText(FTestIniPath, OldFormIni);
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name:= 'TestForm';
    Form.Position:= poDesigned;
    Form.Width := 640;
    Form.Height:= 480;
    Ini.LoadForm(Form, asPosOnly);
    Assert.AreEqual(MulDiv(80,  Form.CurrentPPI, 96), Form.Left,   'Left');
    Assert.AreEqual(MulDiv(60,  Form.CurrentPPI, 96), Form.Top,    'Top');
    Assert.AreEqual(MulDiv(500, Form.CurrentPPI, 96), Form.Width,  'Width');
    Assert.AreEqual(MulDiv(400, Form.CurrentPPI, 96), Form.Height, 'Height');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


procedure TTestIniFileApp.Test_SaveForm_WritesTheMonitorScale;
VAR
  Ini: TIniFileApp;
  Form: TForm;
begin
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  Form:= TForm.CreateNew(NIL);
  TRY
    Form.Name:= 'TestForm';
    Form.HandleNeeded;
    Ini.SaveForm(Form, asPosOnly);
    Assert.AreEqual(Integer(GetDpiForWindow(Form.Handle)), Ini.ReadInteger('TestForm', 'PPI', 0));
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ The form was closed on a monitor with another scale than the form has now. It comes back to the same pixels }
procedure TTestIniFileApp.Test_LoadForm_OtherScale_KeepsPlace;
VAR
  Ini: TIniFileApp;
  Form: TForm;
  SavedPPI: Integer;
begin
  Form:= TForm.CreateNew(NIL);
  SavedPPI:= Form.CurrentPPI * 2;
  TFile.WriteAllText(FTestIniPath, OldFormIni+ 'PPI='+ IntToStr(SavedPPI)+ #13#10);
  Ini := TIniFileApp.Create('TestSection', FTestIniPath);
  TRY
    Form.Name:= 'TestForm';
    Form.Position:= poDesigned;
    Ini.LoadForm(Form, asPosOnly);
    Assert.AreEqual(MulDiv(80, SavedPPI, 96), Form.Left, 'Left');
    Assert.AreEqual(MulDiv(60, SavedPPI, 96), Form.Top,  'Top');
  FINALLY
    FreeAndNil(Form);
    FreeAndNil(Ini);
  END;
end;


{ AsString tests }

{ This test used to guard the call with "if NOT FileExists(TAppDataCore.IniFile)", so on any machine where the
  AppData INI existed the anonymous method did nothing at all and Assert.WillRaise failed with "Method did not
  throw any exceptions" - it passed or failed by luck, which its own comment admitted.
  AsString reads TAppDataCore.IniFile, a path the test cannot redirect, so the file is moved aside for the
  duration of the check and put back in the FINALLY. Nothing is left changed either way. }
procedure TTestIniFileApp.Test_AsString_FileNotExists_ShouldRaise;
VAR
  IniPath, Backup: string;
  Existed: Boolean;
begin
  IniPath:= TAppDataCore.IniFile;
  Assert.IsNotEmpty(IniPath, 'AppData reports no INI path - cannot test AsString');

  Backup := IniPath + '.unittest-backup';
  Existed:= FileExists(IniPath);

  if Existed then
    begin
      if FileExists(Backup)
      then System.SysUtils.DeleteFile(Backup);
      Assert.IsTrue(FileMoveTo(IniPath, Backup), 'Could not move the AppData INI out of the way: ' + IniPath);
    end;

  TRY
    Assert.WillRaise(
      procedure
      begin
        TIniFileApp.AsString;
      end,
      Exception);
  FINALLY
    if Existed then
      begin
        if FileExists(IniPath)
        then System.SysUtils.DeleteFile(IniPath);
        FileMoveTo(Backup, IniPath);
      end;
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestIniFileApp);

end.
