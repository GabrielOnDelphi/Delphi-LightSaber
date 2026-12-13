object frmMain: TfrmMain
  Left = 0
  Top = 0
  Caption = 'Light Saber - No code demo'
  ClientHeight = 211
  ClientWidth = 615
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poDesigned
  TextHeight = 17
  object pnlMain: TPanel
    AlignWithMargins = True
    Left = 3
    Top = 3
    Width = 609
    Height = 205
    Align = alClient
    BevelOuter = bvNone
    TabOrder = 0
    object mmo: TMemo
      AlignWithMargins = True
      Left = 3
      Top = 3
      Width = 455
      Height = 199
      Align = alClient
      Lines.Strings = (
        'This program implements the following features:'
        '     GUI save the status of the form (position on screen, size)'
        '     GUI save the status of the checkboxes/radioboxes'
        '     Event log'
        ''
        'And you have to write 0 lines of code to get the above features!')
      TabOrder = 0
      WordWrap = False
    end
    object Panel1: TPanel
      AlignWithMargins = True
      Left = 464
      Top = 3
      Width = 142
      Height = 199
      Align = alRight
      BevelOuter = bvNone
      TabOrder = 1
      DesignSize = (
        142
        199)
      object RadioButton2: TRadioButton
        Left = 17
        Top = 105
        Width = 113
        Height = 17
        Caption = 'Choice B'
        TabOrder = 0
      end
      object RadioButton1: TRadioButton
        Left = 17
        Top = 82
        Width = 113
        Height = 17
        Caption = 'Choice A'
        TabOrder = 1
      end
      object chkBox2: TCheckBox
        Left = 17
        Top = 40
        Width = 97
        Height = 17
        Caption = 'Checkbox 2'
        TabOrder = 2
      end
      object chkBox1: TCheckBox
        Left = 17
        Top = 16
        Width = 97
        Height = 17
        Caption = 'Checkbox 1'
        TabOrder = 3
      end
      object btnOK: TButton
        Left = 35
        Top = 166
        Width = 75
        Height = 25
        Anchors = [akRight, akBottom]
        Caption = 'Log'
        TabOrder = 4
        OnClick = btnOKClick
      end
    end
  end
end
