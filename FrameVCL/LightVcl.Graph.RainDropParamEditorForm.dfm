object frmRainEditor: TfrmRainEditor
  Left = 0
  Top = 0
  Caption = 'Parameters'
  ClientHeight = 473
  ClientWidth = 590
  Color = clBtnFace
  ParentFont = True
  KeyPreview = True
  Position = poDesigned
  ScreenSnap = True
  ShowHint = True
  OnClose = FormClose
  OnDestroy = FormDestroy
  OnKeyPress = FormKeyPress
  TextHeight = 15
  object imgEffect: TImage
    AlignWithMargins = True
    Left = 10
    Top = 10
    Width = 570
    Height = 120
    Hint = 'What this effect does, shown as a picture.'
    Margins.Left = 10
    Margins.Top = 10
    Margins.Right = 10
    Margins.Bottom = 0
    Align = alTop
    Center = True
    Proportional = True
    Visible = False
  end
  object lblEffectInfo: TLabel
    AlignWithMargins = True
    Left = 12
    Top = 136
    Width = 566
    Height = 15
    Hint = 'What this effect does, in a few words.'
    Margins.Left = 12
    Margins.Top = 6
    Margins.Right = 12
    Margins.Bottom = 4
    Align = alTop
    Caption = 'What this effect does (the text is set at run time)'
    Visible = False
    WordWrap = True
  end
  object Container: TPanel
    AlignWithMargins = True
    Left = 3
    Top = 3
    Width = 584
    Height = 467
    Align = alClient
    BevelOuter = bvNone
    ShowCaption = False
    TabOrder = 0
    DesignSize = (
      584
      467)
    object grpAdvanced: TGroupBox
      Left = 87
      Top = 126
      Width = 398
      Height = 300
      Anchors = [akTop]
      Caption = 'Advanced settings'
      TabOrder = 0
      Visible = False
      object Panel1: TPanel
        AlignWithMargins = True
        Left = 5
        Top = 156
        Width = 388
        Height = 40
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 0
        object lblDamping: TLabel
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 49
          Height = 37
          Hint = 'Density of the liquid. How fast the waves are stopped.'
          Align = alLeft
          Caption = 'Damping'
          Layout = tlCenter
        end
        object trkDamping: TTrackBar
          AlignWithMargins = True
          Left = 90
          Top = 3
          Width = 295
          Height = 34
          Align = alRight
          Max = 99
          Min = 1
          Frequency = 5
          Position = 14
          SelEnd = 18
          SelStart = 11
          TabOrder = 0
          ThumbLength = 25
          OnChange = SettingChanged
        end
      end
      object Panel2: TPanel
        AlignWithMargins = True
        Left = 5
        Top = 20
        Width = 388
        Height = 38
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 1
        object lblFPS: TLabel
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 58
          Height = 35
          Hint = 
            'Desired FPS. You might not reach this FPS number if your deskto' +
            'p resolution is high and your CPU is slow!'#13#10'Default: 18'
          Align = alLeft
          Caption = 'Target FPS:'
          Layout = tlCenter
        end
        object spnTargetFPS: TSpinEdit
          Left = 80
          Top = 9
          Width = 47
          Height = 24
          Hint = 
            'Animation speed.'#13#10'The higher the speed, the more CPU needed.'#13#10'Al' +
            'so, the CPU depends on the area in which it rains (the larger the' +
            ' area, the higher the CPU load).'#13#10 +
            'Smoothest when the monitor refresh rate divides evenly by this value. ' +
            'On a 60 Hz monitor: 60, 30, 20, 15. On a 144 Hz monitor: 144, 72, 48, 36, 24.'
          Increment = 2
          MaxValue = 100
          MinValue = 1
          TabOrder = 0
          Value = 24
          OnChange = SettingChanged
        end
      end
      object Panel3: TPanel
        AlignWithMargins = True
        Left = 5
        Top = 64
        Width = 388
        Height = 40
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 2
        object lblWaveAmp: TLabel
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 75
          Height = 37
          Align = alLeft
          Caption = 'Wave amplitude'
          Layout = tlCenter
        end
        object trkWaveAmp: TTrackBar
          AlignWithMargins = True
          Left = 90
          Top = 3
          Width = 295
          Height = 34
          Align = alRight
          Max = 20
          Min = 1
          Frequency = 5
          Position = 3
          SelEnd = 4
          SelStart = 2
          TabOrder = 0
          ThumbLength = 25
          OnChange = SettingChanged
        end
      end
      object Panel4: TPanel
        AlignWithMargins = True
        Left = 5
        Top = 110
        Width = 388
        Height = 40
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 3
        object Label1: TLabel
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 83
          Height = 37
          Align = alLeft
          Caption = 'Wave travel dist'
          Layout = tlCenter
        end
        object trkTravelDist: TTrackBar
          AlignWithMargins = True
          Left = 90
          Top = 3
          Width = 295
          Height = 34
          Align = alRight
          Max = 2000
          Min = 10
          Frequency = 100
          Position = 500
          SelEnd = 800
          SelStart = 400
          TabOrder = 0
          ThumbLength = 25
          OnChange = SettingChanged
        end
      end
      object Panel5: TPanel
        AlignWithMargins = True
        Left = 5
        Top = 202
        Width = 388
        Height = 40
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 4
        object lblDropInterv: TLabel
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 81
          Height = 37
          Hint = '[in milliseconds]'
          Align = alLeft
          Caption = 'Droplet interval'
          Layout = tlCenter
        end
        object trkDropInterv: TTrackBar
          AlignWithMargins = True
          Left = 90
          Top = 3
          Width = 295
          Height = 34
          Hint = 'milliseconds'
          Align = alRight
          Max = 1000
          Min = 1
          Frequency = 50
          Position = 90
          SelEnd = 150
          SelStart = 50
          TabOrder = 0
          ThumbLength = 25
          OnChange = SettingChanged
        end
      end
      object pnlMouseDrops: TPanel
        AlignWithMargins = True
        Left = 5
        Top = 248
        Width = 388
        Height = 38
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 5
        DesignSize = (
          388
          38)
        object lblMouseInterv: TLabel
          Left = 228
          Top = 10
          Width = 69
          Height = 15
          Hint = 'Time between drops at mouse position (ms)'
          Anchors = [akRight, akBottom]
          Caption = 'Interval (ms):'
        end
        object chkMouseDrops: TCheckBox
          Left = 3
          Top = 10
          Width = 120
          Height = 17
          Hint = 'Create water drops where the mouse cursor is.'
          Anchors = [akLeft, akBottom]
          Caption = 'Follow mouse'
          TabOrder = 0
          OnClick = SettingChanged
        end
        object spnMouseInterv: TSpinEdit
          Left = 310
          Top = 7
          Width = 60
          Height = 24
          Hint = 'Time between drops at mouse cursor position'
          Anchors = [akRight, akBottom]
          Increment = 10
          MaxValue = 1000
          MinValue = 10
          TabOrder = 1
          Value = 100
          OnChange = SettingChanged
        end
      end
    end
    object GroupBox2: TGroupBox
      Left = 119
      Top = 26
      Width = 334
      Height = 81
      Anchors = [akTop]
      Caption = 'Rain intensity '
      TabOrder = 1
      object trkRain: TTrackBar
        Left = 10
        Top = 30
        Width = 231
        Height = 42
        Hint = 
          'Predefined setting. '#13#10'Controls all settings in "Advanced" at on' +
          'ce.'#13#10#13#10'Left side -> Slow rain.'#13#10'Right side -> Storm'
        Max = 4
        Position = 1
        SelEnd = 1
        SelStart = 1
        TabOrder = 0
        ThumbLength = 25
        TickMarks = tmBoth
        OnChange = trkRainChange
      end
      object btnAdvanced: TButton
        Left = 257
        Top = 40
        Width = 62
        Height = 25
        Caption = 'Advanced'
        TabOrder = 1
        OnClick = btnAdvancedClick
      end
    end
    object pnlBtm: TPanel
      Left = 0
      Top = 431
      Width = 584
      Height = 36
      Align = alBottom
      TabOrder = 2
      object btnOk: TButton
        AlignWithMargins = True
        Left = 298
        Top = 4
        Width = 90
        Height = 28
        Hint = 'Keep the settings. The effect already shows them.'
        Align = alRight
        Caption = 'OK'
        Default = True
        ModalResult = 1
        TabOrder = 0
        OnClick = btnOkClick
      end
      object btnReset: TButton
        AlignWithMargins = True
        Left = 394
        Top = 4
        Width = 90
        Height = 28
        Hint =
          'Put the default settings into the controls. The effect shows the' +
          'm at once. Cancel undoes it.'
        Align = alRight
        Caption = 'Reset'
        TabOrder = 1
        OnClick = btnResetClick
      end
      object btnCancel: TButton
        AlignWithMargins = True
        Left = 490
        Top = 4
        Width = 90
        Height = 28
        Hint = 'Put back the settings the effect had when this window opened.'
        Align = alRight
        Cancel = True
        Caption = 'Cancel'
        ModalResult = 2
        TabOrder = 2
      end
    end
  end
end
