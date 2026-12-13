object FrameLog: TFrameLog
  Left = 0
  Top = 0
  Width = 763
  Height = 425
  AutoScroll = True
  TabOrder = 0
  DesignSize = (
    763
    425)
  object btnShowLog: TButton
    Left = 246
    Top = 21
    Width = 272
    Height = 45
    Hint = 'Open the window that shows the log of this program'
    Anchors = [akTop]
    Caption = 'Show the log window'
    TabOrder = 0
    OnClick = btnShowLogClick
  end
  object btnLogHint: TButton
    Left = 246
    Top = 81
    Width = 272
    Height = 34
    Hint = 'Add a test line of level "Hint" to the log'
    Anchors = [akTop]
    Caption = 'Send msg to log (hint)'
    TabOrder = 1
    OnClick = btnLogHintClick
  end
  object btnLogInfo: TButton
    Left = 246
    Top = 123
    Width = 272
    Height = 34
    Hint = 'Add a test line of level "Info" to the log'
    Anchors = [akTop]
    Caption = 'Send msg to log (Info)'
    TabOrder = 2
    OnClick = btnLogInfoClick
  end
  object btnLogVerb: TButton
    Left = 246
    Top = 164
    Width = 272
    Height = 34
    Hint = 'Add a test line of level "Verbose" to the log'
    Anchors = [akTop]
    Caption = 'Send msg to log (Verbose)'
    TabOrder = 3
    OnClick = btnLogVerbClick
  end
  object btnLogImpo: TButton
    Left = 246
    Top = 206
    Width = 272
    Height = 34
    Hint = 'Add a test line of level "Important" to the log'
    Anchors = [akTop]
    Caption = 'Send msg to log (Important)'
    TabOrder = 4
    OnClick = btnLogImpoClick
  end
  object btnLogWarn: TButton
    Left = 246
    Top = 248
    Width = 272
    Height = 34
    Hint = 'Add a test line of level "Warning" to the log'
    Anchors = [akTop]
    Caption = 'Send msg to log (Warning)'
    TabOrder = 5
    OnClick = btnLogWarnClick
  end
  object btnLogError: TButton
    Left = 246
    Top = 289
    Width = 272
    Height = 34
    Hint = 'Add a test line of level "Error" to the log'
    Anchors = [akTop]
    Caption = 'Send msg to log (Error)'
    TabOrder = 6
    OnClick = btnLogErrorClick
  end
  object btnLogEmpty: TButton
    Left = 246
    Top = 331
    Width = 272
    Height = 34
    Hint = 'Add an empty line to the log'
    Anchors = [akTop]
    Caption = 'Send empty line'
    TabOrder = 7
    OnClick = btnLogEmptyClick
  end
  object btnLogBold: TButton
    Left = 246
    Top = 373
    Width = 272
    Height = 34
    Hint = 'Add a test line in bold to the log'
    Anchors = [akTop]
    Caption = 'Send bold text'
    TabOrder = 8
    OnClick = btnLogBoldClick
  end
end
