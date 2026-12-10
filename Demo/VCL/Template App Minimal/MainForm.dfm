object frmMain: TfrmMain
  Left = 0
  Top = 0
  Caption = 'Light Saber - No code demo'
  ClientHeight = 212
  ClientWidth = 425
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poDesigned
  TextHeight = 17
  object lblInfo: TLabel
    AlignWithMargins = True
    Left = 3
    Top = 3
    Width = 419
    Height = 34
    Align = alTop
    Alignment = taCenter
    Caption = 
      'This program will save the status of the checkboxes and the form' +
      ' position. You have to write 0 lines of code for that.'
    Layout = tlCenter
    WordWrap = True
  end
  object pnlMain: TPanel
    AlignWithMargins = True
    Left = 3
    Top = 40
    Width = 419
    Height = 169
    Align = alClient
    BevelOuter = bvNone
    TabOrder = 0
    DesignSize = (
      419
      169)
    object btnOK: TButton
      Left = 340
      Top = 141
      Width = 75
      Height = 25
      Anchors = [akRight, akBottom]
      Caption = 'OK'
      TabOrder = 0
    end
    object chkBox1: TCheckBox
      Left = 16
      Top = 21
      Width = 97
      Height = 17
      Caption = 'Checkbox 1'
      TabOrder = 1
    end
    object RadioButton1: TRadioButton
      Left = 16
      Top = 93
      Width = 113
      Height = 17
      Caption = 'Choice A'
      TabOrder = 2
    end
    object RadioButton2: TRadioButton
      Left = 16
      Top = 116
      Width = 113
      Height = 17
      Caption = 'Choice B'
      TabOrder = 3
    end
    object chkBox2: TCheckBox
      Left = 16
      Top = 45
      Width = 97
      Height = 17
      Caption = 'Checkbox 2'
      TabOrder = 4
    end
  end
end
