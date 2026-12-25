object frmComposer: TfrmComposer
  Left = 18
  Top = 400
  AlphaBlend = True
  AlphaBlendValue = 250
  BorderIcons = [biSystemMenu, biMinimize]
  BorderStyle = bsSizeToolWin
  Caption = 'Email composer'
  ClientHeight = 372
  ClientWidth = 678
  Color = clBtnFace
  DoubleBuffered = True
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  Position = poDesigned
  ScreenSnap = True
  ShowHint = True
  SnapBuffer = 3
  OnDestroy = FormDestroy
  TextHeight = 13
  object splitComposer: TCubicSplitter
    Left = 186
    Top = 0
    Height = 329
    ResizeStyle = rsUpdate
  end
  object pnlBottom: TPanel
    AlignWithMargins = True
    Left = 192
    Top = 3
    Width = 483
    Height = 323
    Align = alClient
    BevelOuter = bvNone
    DoubleBuffered = False
    ParentDoubleBuffered = False
    TabOrder = 0
    DesignSize = (
      483
      323)
    object lblWarn: TLabel
      Left = 0
      Top = 0
      Width = 483
      Height = 16
      Hint = 
        'Things to check:'#13#10'  * personal antivirus/firewall'#13#10'  * MS Window' +
        's firewall'#13#10'  * router settings (especially the email port)'#13#10'  *' +
        ' ISP email policy'#13#10'  * ISP firewall'#13#10'  * email server settings (' +
        'address, password, port)'
      Align = alTop
      Alignment = taCenter
      Caption = 'Please make sure the application is not blocked by your firewall'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clRed
      Font.Height = -13
      Font.Name = 'Tahoma'
      Font.Style = [fsBold]
      ParentFont = False
      Visible = False
      StyleElements = [seClient, seBorder]
    end
    object lblInfoAttachment: TLabel
      AlignWithMargins = True
      Left = 3
      Top = 255
      Width = 477
      Height = 13
      Align = alBottom
      Caption = 
        'Note: The program will automatically attach the wallpaper to the' +
        ' email.'
      Visible = False
    end
    object mmoEmailBody: TMemo
      AlignWithMargins = True
      Left = 9
      Top = 72
      Width = 465
      Height = 177
      Hint = 'Email body'
      Margins.Left = 9
      Margins.Top = 9
      Margins.Right = 9
      Align = alClient
      Color = 15988211
      DoubleBuffered = True
      Lines.Strings = (
        'Hello')
      ParentDoubleBuffered = False
      ParentShowHint = False
      ScrollBars = ssBoth
      ShowHint = True
      TabOrder = 1
    end
    object btnAttachment: TBitBtn
      Left = 431
      Top = 73
      Width = 32
      Height = 22
      Hint = 'Browse'
      Anchors = [akTop, akRight]
      Caption = '...'
      Enabled = False
      ParentShowHint = False
      ShowHint = True
      TabOrder = 0
      Visible = False
    end
    object Panel1: TPanel
      AlignWithMargins = True
      Left = 3
      Top = 19
      Width = 477
      Height = 41
      Align = alTop
      BevelOuter = bvNone
      ShowCaption = False
      TabOrder = 2
      DesignSize = (
        477
        41)
      object edtSubject: TLabeledEdit
        Left = 6
        Top = 16
        Width = 457
        Height = 21
        Anchors = [akLeft, akTop, akRight]
        Color = 15988211
        DoubleBuffered = True
        EditLabel.Width = 36
        EditLabel.Height = 13
        EditLabel.Caption = 'Subject'
        ParentDoubleBuffered = False
        ParentShowHint = False
        ShowHint = True
        TabOrder = 0
        Text = ''
      end
    end
    object edtAttachment: TlightPathEdit
      AlignWithMargins = True
      Left = 9
      Top = 271
      Width = 465
      Height = 49
      Margins.Left = 9
      Margins.Right = 9
      InputType = itFile
      ShowCreateBtn = False
      Align = alBottom
      Caption = 'File'
      TabOrder = 3
    end
  end
  object pnlBottomToolBar: TPanel
    AlignWithMargins = True
    Left = 2
    Top = 331
    Width = 674
    Height = 39
    Margins.Left = 2
    Margins.Top = 2
    Margins.Right = 2
    Margins.Bottom = 2
    Align = alBottom
    BevelKind = bkSoft
    BevelOuter = bvNone
    TabOrder = 1
    object btnServSett: TButton
      AlignWithMargins = True
      Left = 562
      Top = 5
      Width = 105
      Height = 25
      Margins.Top = 5
      Margins.Bottom = 5
      Align = alRight
      Caption = 'Server settings'
      TabOrder = 0
      OnClick = btnServSettClick
    end
    object btnSaveIni: TButton
      AlignWithMargins = True
      Left = 481
      Top = 5
      Width = 75
      Height = 25
      Hint = 
        'Save the text of the email.'#13#10'It is also saved automatically when' +
        ' you close this window.'
      Margins.Top = 5
      Margins.Bottom = 5
      Align = alRight
      Caption = 'Save'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 1
      OnClick = btnSaveIniClick
    end
    object btnSendMail: TBitBtn
      AlignWithMargins = True
      Left = 3
      Top = 1
      Width = 122
      Height = 33
      Margins.Top = 1
      Margins.Bottom = 1
      Align = alLeft
      Caption = 'Send email'
      Glyph.Data = {
        76010000424D7601000000000000760000002800000020000000100000000100
        04000000000000010000120B0000120B00001000000000000000000000000000
        800000800000008080008000000080008000808000007F7F7F00BFBFBF000000
        FF0000FF000000FFFF00FF000000FF00FF00FFFF0000FFFFFF00300000000000
        000037777777777777770FFFFFFFFFFFFFF07F3333FFF33333370FFFF777FFFF
        FFF07F333777333333370FFFFFFFFFFFFFF07F3333FFFFFF33370FFFF7777BBF
        FFF07F333777777F3FF70FFFFFFFB9BF1CC07F3FFF337F7377770F777FFFB99B
        C1C07F7773337F377F370FFFFFFFB9BBC1C07FFFFFFF7F337FF700000077B999
        B000777777777F33777733337377B9999B33333F733373F337FF3377377B99BB
        9BB33377F337F377377F3737377B9B79B9B737F73337F7F7F37F33733777BB7B
        BBB73373333377F37F3737333777BB777B9B3733333377F337F7333333777B77
        77BB3333333337333377333333333777337B3333333333333337}
      NumGlyphs = 2
      ParentShowHint = False
      ShowHint = True
      TabOrder = 2
      OnClick = btnSendMailClick
    end
  end
  object pnlTop: TPanel
    AlignWithMargins = True
    Left = 3
    Top = 3
    Width = 180
    Height = 323
    Align = alLeft
    BevelOuter = bvNone
    TabOrder = 2
    DesignSize = (
      180
      323)
    object ledFrom: TLabeledEdit
      Left = 10
      Top = 28
      Width = 163
      Height = 21
      Hint = 'Your email address'
      Anchors = [akLeft, akTop, akRight]
      Color = 15726069
      DoubleBuffered = True
      EditLabel.Width = 24
      EditLabel.Height = 13
      EditLabel.Caption = 'From'
      ParentDoubleBuffered = False
      ParentShowHint = False
      ShowHint = True
      TabOrder = 0
      Text = ''
    end
    object edtTo: TLabeledEdit
      Left = 10
      Top = 76
      Width = 163
      Height = 21
      Hint = 
        'Your friend'#39's email.'#13#10'You can add more email addresses, comma se' +
        'parated.'
      Anchors = [akLeft, akTop, akRight]
      Color = 15726069
      DoubleBuffered = True
      EditLabel.Width = 12
      EditLabel.Height = 13
      EditLabel.Caption = 'To'
      ParentDoubleBuffered = False
      ParentShowHint = False
      ShowHint = True
      TabOrder = 1
      Text = ''
    end
    object chkSendAsHtml: TLightCheckBox
      AlignWithMargins = True
      Left = 9
      Top = 303
      Width = 168
      Height = 17
      Hint = 
        'Check it if you want to send HTML formatted emails (if you have H' +
        'TML code in the '#39'Email body'#39').'
      Margins.Left = 9
      Align = alBottom
      Caption = 'Send as HTML'
      TabOrder = 3
      AutoSize = True
    end
    object chkInternalSMTP: TLightCheckBox
      AlignWithMargins = True
      Left = 9
      Top = 280
      Width = 168
      Height = 17
      Hint = 
        'We preconfigured a Gmail account for you.'#13#10'However, GMail is fam' +
        'ous for blocking some messages.'#13#10'If it fails, use your own Gmail' +
        ' account or a different email server (see the '#39'Server settings'#39' ' +
        'button).'
      Margins.Left = 9
      Align = alBottom
      Caption = 'Use internal email server'
      TabOrder = 4
      Visible = False
      OnClick = chkInternalSMTPClick
      AutoSize = True
    end
  end
  object SMTP: TIdSMTP
    IOHandler = SSLIOHandler
    OnConnected = SMTPConnected
    OnDisconnected = SMTPDisconnected
    OnStatus = SMTPStatus
    OnTLSNotAvailable = SMTPTLSNotAvailable
    OnFailedRecipient = SMTPFailedRecipient
    OnWork = SMTPWork
    OnWorkBegin = SMTPWorkBegin
    OnWorkEnd = SMTPWorkEnd
    Host = 'smtp.gmail.com'
    Port = 587
    SASLMechanisms = <>
    UseTLS = utUseExplicitTLS
    Left = 374
    Top = 288
  end
  object SSLIOHandler: TIdSSLIOHandlerSocketOpenSSL
    Destination = 'smtp.gmail.com:587'
    Host = 'smtp.gmail.com'
    MaxLineAction = maException
    Port = 587
    DefaultPort = 0
    SSLOptions.Method = sslvSSLv23
    SSLOptions.SSLVersions = [sslvTLSv1, sslvTLSv1_1, sslvTLSv1_2]
    SSLOptions.Mode = sslmClient
    SSLOptions.VerifyMode = []
    SSLOptions.VerifyDepth = 0
    OnStatus = SslIOHandlerStatus
    OnStatusInfo = SslIOHandlerStatusInfo
    Left = 376
    Top = 228
  end
end
