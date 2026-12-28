object frmSmtpSettings: TfrmSmtpSettings
  Left = 0
  Top = 0
  AlphaBlend = True
  AlphaBlendValue = 250
  BorderIcons = [biSystemMenu, biMinimize]
  BorderStyle = bsToolWindow
  Caption = 'Email server settings'
  ClientHeight = 311
  ClientWidth = 557
  Color = clBtnFace
  DoubleBuffered = True
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poDesigned
  ShowHint = True
  OnCreate = FormCreate
  DesignSize = (
    557
    311)
  TextHeight = 13
  object grpSettings: TGroupBox
    AlignWithMargins = True
    Left = 7
    Top = 5
    Width = 544
    Height = 301
    Anchors = [akLeft, akTop, akRight, akBottom]
    TabOrder = 0
    DesignSize = (
      544
      301)
    object lblPort: TLabel
      Left = 41
      Top = 197
      Width = 20
      Height = 13
      Caption = 'Port'
    end
    object inetAllowLessSecure: TLabel
      Left = 2
      Top = 286
      Width = 540
      Height = 13
      Cursor = crHandPoint
      Hint = 'https://support.google.com/mail/answer/185833'
      Align = alBottom
      Alignment = taCenter
      Caption = 
        'GMail needs an app password. Click here to see how to make one.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clPurple
      Font.Height = -12
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
      OnClick = inetAllowLessSecureClick
    end
    object ledHost: TLabeledEdit
      Left = 41
      Top = 169
      Width = 138
      Height = 21
      Hint = 'Could be something as:  mail.YourDomain.com'
      EditLabel.Width = 93
      EditLabel.Height = 13
      EditLabel.Caption = 'Host (SMTP server)'
      EditLabel.Font.Charset = DEFAULT_CHARSET
      EditLabel.Font.Color = clWindowText
      EditLabel.Font.Height = -11
      EditLabel.Font.Name = 'MS Sans Serif'
      EditLabel.Font.Style = []
      EditLabel.ParentFont = False
      TabOrder = 0
      Text = ''
      TextHint = 'mail.YourServer.com'
    end
    object edtPsw: TLabeledEdit
      Left = 41
      Top = 97
      Width = 138
      Height = 21
      Hint = 
        'Note: The password is stored to disk encrypted but the encryptio' +
        'n is not very strong.'
      EditLabel.Width = 46
      EditLabel.Height = 13
      EditLabel.Caption = 'Password'
      EditLabel.Font.Charset = DEFAULT_CHARSET
      EditLabel.Font.Color = clWindowText
      EditLabel.Font.Height = -11
      EditLabel.Font.Name = 'MS Sans Serif'
      EditLabel.Font.Style = []
      EditLabel.ParentFont = False
      PasswordChar = '*'
      TabOrder = 1
      Text = ''
      TextHint = '**********'
    end
    object spnPort: TSpinEdit
      Left = 41
      Top = 213
      Width = 65
      Height = 22
      Hint = 'Usually 587 (explicit TLS), 465 (implicit TLS) or 25.'#13#10'GMail is 587.'
      MaxValue = 65535
      MinValue = 0
      TabOrder = 2
      Value = 587
    end
    object edtUserName: TLabeledEdit
      Left = 41
      Top = 52
      Width = 138
      Height = 21
      Hint = 'in many cases it also works with a blank password.'
      DoubleBuffered = True
      EditLabel.Width = 51
      EditLabel.Height = 13
      EditLabel.Caption = 'User name'
      EditLabel.Font.Charset = DEFAULT_CHARSET
      EditLabel.Font.Color = clWindowText
      EditLabel.Font.Height = -11
      EditLabel.Font.Name = 'MS Sans Serif'
      EditLabel.Font.Style = []
      EditLabel.ParentFont = False
      ParentDoubleBuffered = False
      TabOrder = 3
      Text = ''
      TextHint = 'JohnLennon@Gmail.com'
    end
    object grpTLS: TGroupBox
      Left = 308
      Top = 70
      Width = 196
      Height = 147
      Hint =
        'Check your server documentation to see if it uses TLS or not.'#13#10'M' +
        'odern servers are using TLS now.'
      Anchors = [akTop, akRight]
      Caption = 'Authentication type'
      TabOrder = 4
      object radTslNone: TLightRadioButton
        Left = 20
        Top = 37
        Width = 97
        Height = 17
        Hint = 'Default'
        Caption = 'No TLS support'
        TabOrder = 0
        AutoSize = True
      end
      object radTslImplic: TLightRadioButton
        Left = 20
        Top = 60
        Width = 77
        Height = 17
        Caption = 'Implicit TLS'
        TabOrder = 1
        AutoSize = True
      end
      object radTslExpl: TLightRadioButton
        Left = 20
        Top = 83
        Width = 77
        Height = 17
        Hint = 'unencrypted connection '#13#10'STARTTLS '
        Caption = 'Explicit TLS'
        TabOrder = 2
        AutoSize = True
      end
      object radTslRequire: TLightRadioButton
        Left = 20
        Top = 106
        Width = 81
        Height = 17
        Hint = 'encrypted connection'
        Caption = 'Require TLS'
        TabOrder = 3
        AutoSize = True
      end
    end
    object btnShowPassword: TButton
      Left = 185
      Top = 96
      Width = 60
      Height = 22
      Hint = 'Show password'
      Caption = 'Show'
      TabOrder = 5
      OnClick = btnShowPasswordClick
    end
    object btnGMailDef: TButton
      Left = 378
      Top = 6
      Width = 160
      Height = 25
      Hint = 
        'You don'#39't have your own email server? (Don'#39't worry; only compute' +
        'r geeks have one.)'#13#10'Use a public service like Google or Yahoo ' +
        'to send your emails.'#13#10'We will fill in geeky settings (port, SMTP' +
        ' server). '#13#10'You only fill your email address and email password.' +
        #13#10#13#10'Note:'#13#10'GMail needs an app password instead of your normal ' +
        'password.'#13#10'Turn on 2-Step Verification in your Google account, ' +
        'make an app password, and type it into the Password box.'
      Anchors = [akTop, akRight]
      Caption = 'Use GMail defaults'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 6
      OnClick = btnGMailDefClick
    end
  end
end
