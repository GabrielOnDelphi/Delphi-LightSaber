object ResizeParameters: TResizeParameters
  Left = 0
  Top = 0
  Width = 432
  Height = 258
  Anchors = []
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  ParentFont = False
  TabOrder = 0
  object chkZoomMax: TCheckBox
    Left = 111
    Top = 15
    Width = 158
    Height = 16
    Hint =
      'Very small images will look pixelated if they are enlarged too m' +
      'uch.'#13#10'This feature will prevent this from happening.'
    TabStop = False
    Caption = 'Enlarge no more than'
    TabOrder = 1
    OnClick = GUIChanged
  end
  object numForceHeight: TNumberBox
    Left = 137
    Top = 220
    Width = 91
    Height = 23
    AutoSize = False
    LargeStep = 100.000000000000000000
    MinValue = 16.000000000000000000
    MaxValue = 20000.000000000000000000
    ParentColor = True
    SmallStep = 10.000000000000000000
    TabOrder = 12
    Value = 600.000000000000000000
    SpinButtonOptions.Placement = nbspInline
    OnChange = GUIChanged
  end
  object numForceWidth: TNumberBox
    Left = 137
    Top = 187
    Width = 91
    Height = 23
    AutoSize = False
    LargeStep = 100.000000000000000000
    MinValue = 16.000000000000000000
    MaxValue = 20000.000000000000000000
    ParentColor = True
    SmallStep = 10.000000000000000000
    TabOrder = 10
    Value = 800.000000000000000000
    SpinButtonOptions.Placement = nbspInline
    OnChange = GUIChanged
  end
  object radForceHeight: TRadioButton
    Left = 15
    Top = 223
    Width = 115
    Height = 16
    Caption = 'Force height to'
    TabOrder = 11
    OnClick = GUIChanged
  end
  object radForceWidth: TRadioButton
    Left = 15
    Top = 190
    Width = 111
    Height = 16
    Caption = 'Force width to'
    TabOrder = 9
    OnClick = GUIChanged
  end
  object radStretch: TRadioButton
    Left = 111
    Top = 152
    Width = 74
    Height = 16
    Caption = 'Stretch'
    TabOrder = 8
    OnClick = GUIChanged
  end
  object radZoomAuto: TRadioButton
    Left = 15
    Top = 15
    Width = 91
    Height = 16
    Hint = 
      'The program will automatically:'#13#10'* Choose the filling (fill/fit)' +
      ' based on wallpaper aspect ratio'#13#10'* Enlarge small images to fit ' +
      'the desktop'#13#10'* Reduce large images to fit the desktop'#13#10#13#10'[Strong' +
      'ly recommended to keep this option active]'
    Caption = 'Auto zoom'
    Checked = True
    TabOrder = 0
    OnClick = GUIChanged
  end
  object radZoomCustom: TRadioButton
    Left = 15
    Top = 48
    Width = 115
    Height = 16
    Hint = 'Manual zoom.'
    Caption = 'Custom zoom:'
    TabOrder = 3
    OnClick = GUIChanged
  end
  object radZoomFill: TRadioButton
    Left = 15
    Top = 115
    Width = 344
    Height = 16
    Caption = 'Fill (enlarge until no empty space is left around image)'
    TabOrder = 6
    OnClick = GUIChanged
  end
  object radZoomFit: TRadioButton
    Left = 15
    Top = 81
    Width = 344
    Height = 16
    Caption = 'Fit (enlarge until one border touches the screen edge)'
    TabOrder = 5
    OnClick = GUIChanged
  end
  object radZoomNone: TRadioButton
    Left = 15
    Top = 152
    Width = 81
    Height = 16
    Caption = 'No zoom'
    TabOrder = 7
    OnClick = GUIChanged
  end
  object spnZoomCustom: TNumberBox
    Left = 136
    Top = 44
    Width = 78
    Height = 23
    Hint = 
      'Increase/decrease the image size with the specified zoom.'#13#10#13#10' Ex' +
      'ample: '#13#10'Use 0.9 to decrease image to 90% of its original size. ' +
      #13#10'Use 1.1 to increase image with 10% (to 110).'#13#10'Use 2.0 to doubl' +
      'e the size of the image.'#13#10
    AutoSize = False
    Mode = nbmFloat
    MinValue = 0.050000000000000000
    MaxValue = 20.000000000000000000
    ParentColor = True
    SmallStep = 0.100000000000000000
    TabOrder = 4
    Value = 1.500000000000000000
    SpinButtonOptions.Placement = nbspInline
    NegativeValueColor = clRed
    OnChange = GUIChanged
  end
  object lblZoomMaxPct: TLabel
    Left = 318
    Top = 15
    Width = 11
    Height = 17
    Caption = '%'
  end
  object spnZoomMax: TSpinEdit
    Left = 272
    Top = 12
    Width = 43
    Height = 27
    Hint = 'Default value: 50%. 0% = the image is never enlarged.'
    AutoSize = False
    Increment = 2
    MaxLength = 3
    MaxValue = 95
    MinValue = 0
    ParentColor = True
    TabOrder = 2
    Value = 30
    OnChange = GUIChanged
  end
end
