object frmMain: TfrmMain
  Left = 891
  Top = 327
  AlphaBlendValue = 249
  Caption = 'Template App'
  ClientHeight = 370
  ClientWidth = 747
  Color = clBtnFace
  Constraints.MinHeight = 300
  Constraints.MinWidth = 350
  DoubleBuffered = True
  Font.Charset = ANSI_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  GlassFrame.Enabled = True
  Menu = MainMenu
  Position = poDesigned
  ScreenSnap = True
  ShowHint = True
  SnapBuffer = 5
  OnClose = FormClose
  OnCreate = FormCreate
  TextHeight = 17
  object pgCtrl: TPageControl
    Left = 0
    Top = 0
    Width = 747
    Height = 370
    ActivePage = tabMain
    Align = alClient
    TabOrder = 0
    object tabMain: TTabSheet
      Caption = 'Main tab'
      object pnlRight: TPanel
        AlignWithMargins = True
        Left = 551
        Top = 3
        Width = 185
        Height = 332
        Align = alRight
        BevelOuter = bvNone
        TabOrder = 0
        object btnStart: TButton
          AlignWithMargins = True
          Left = 3
          Top = 276
          Width = 179
          Height = 53
          Align = alBottom
          Caption = 'START'
          TabOrder = 0
        end
        object chkBox1: TCheckBox
          Left = 16
          Top = 13
          Width = 97
          Height = 17
          Caption = 'Checkbox 1'
          TabOrder = 1
        end
        object RadioButton1: TRadioButton
          Left = 16
          Top = 79
          Width = 113
          Height = 17
          Caption = 'Choice A'
          TabOrder = 2
        end
        object RadioButton2: TRadioButton
          Left = 16
          Top = 102
          Width = 113
          Height = 17
          Caption = 'Choice B'
          TabOrder = 3
        end
        object chkBox2: TCheckBox
          Left = 16
          Top = 37
          Width = 97
          Height = 17
          Caption = 'Checkbox 2'
          TabOrder = 4
        end
      end
      object mmo: TMemo
        AlignWithMargins = True
        Left = 3
        Top = 3
        Width = 542
        Height = 332
        Align = alClient
        Lines.Strings = (
          'This program implements the following features:'
          '     EULA box'
          '     Home page on startup'
          '     GUI save the status of the form (position on screen, size)'
          '     GUI save the status of the checkboxes/radioboxes'
          '     GUI minimizable to taskbar or to system tray'
          
            '     Trial protection (via the private Proteus library - compile' +
            'd only when PROTEUS is defined)'
          '     Event log'
          '     Create startmenu/desktop shortcut (on first run)'
          
            '     Associates itself with its own file extension (app starts w' +
            'hen the user double clicks a '#39'.LightSaber'#39' file in Explorer'
          '     "Beta tester" mode'
          ''
          'And you have to write 0 lines of code for the above features!')
        TabOrder = 1
        WordWrap = False
      end
    end
    object tabSecondary: TTabSheet
      Caption = 'Another tab'
      ImageIndex = 1
    end
  end
  object MainMenu: TMainMenu
    Left = 63
    Top = 51
  end
  object Actions: TActionList
    Left = 130
    Top = 51
  end
end
