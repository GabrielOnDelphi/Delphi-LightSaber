inherited frmSettings: TfrmSettings
  TextHeight = 17
  inherited pgCtrl: TPageControl
    object tabUserDefined: TTabSheet
      Caption = 'User defined'
      ImageIndex = 3
      DesignSize = (
        592
        386)
      object grpUser: TGroupBox
        Left = 121
        Top = 83
        Width = 350
        Height = 230
        Anchors = []
        Caption = 'User defined'
        ParentShowHint = False
        ShowHint = True
        TabOrder = 0
        object Label1: TLabel
          Left = 56
          Top = 137
          Width = 75
          Height = 17
          Caption = 'User defined'
        end
        object spnUser: TSpinEdit
          Left = 146
          Top = 134
          Width = 63
          Height = 27
          Hint = 'Example setting, stored in TGuiSettings.iUser'
          Increment = 10
          MaxValue = 0
          MinValue = 0
          TabOrder = 0
          Value = 100
        end
        object chkUser: TCheckBox
          Left = 56
          Top = 89
          Width = 122
          Height = 17
          Hint = 'Example setting, stored in TGuiSettings.bUser'
          Caption = 'User defined'
          TabOrder = 1
        end
      end
    end
  end
end
