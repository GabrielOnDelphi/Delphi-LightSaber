object frmMain: TfrmMain
  Left = 0
  Top = 0
  Caption = 'Light Saber - Visual Controls'
  ClientHeight = 536
  ClientWidth = 895
  Color = clBtnFace
  Font.Charset = ANSI_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Calibri'
  Font.Style = []
  Position = poDesigned
  ShowHint = True
  OnShow = FormShow
  TextHeight = 15
  object PageControl: TPageControl
    AlignWithMargins = True
    Left = 3
    Top = 3
    Width = 889
    Height = 507
    ActivePage = TabSheet1
    Align = alClient
    TabOrder = 0
    object TabSheet1: TTabSheet
      Caption = 'Basics'
      object CheckListBox: TLightCheckListBox
        Left = 577
        Top = 213
        Width = 185
        Height = 95
        Hint =
          'TLightCheckListBox - unit LightVcl.Visual.CheckListBox'#13#10'A TCheck' +
          'ListBox with helpers: SelectedItem, SelectItem, FindItem and Che' +
          'ckItem (check an item by its text).'
        ItemHeight = 17
        Items.Strings = (
          'ListBox:'
          ' Item1'
          ' Item2'
          ' Item3')
        TabOrder = 0
      end
      object ComboBox: TLightComboBox
        Left = 133
        Top = 221
        Width = 185
        Height = 22
        Hint =
          'TLightComboBox - unit LightVcl.Visual.ComboBox'#13#10'A TComboBox with' +
          ' helpers to read and set the selection (SelectedItem, SelectItem' +
          ', SelectedObject). With DualItems, an item holds an internal com' +
          'mand plus the name shown on screen.'
        Style = csOwnerDrawFixed
        ItemIndex = 0
        TabOrder = 1
        Text = 'ComboBox'
        Items.Strings = (
          'ComboBox'
          ' Item1'
          ' Item2'
          ' Item3'
          ' Item4')
      end
      object CubicPanel: TCubicPanel
        Left = 133
        Top = 95
        Width = 185
        Height = 109
        Hint =
          'TCubicPanel - unit LightVcl.Visual.Panel'#13#10'A panel with a word-wra' +
          'pped (multi-line) caption. It can list its child controls from ' +
          'top to bottom (FirstControl, NextControl).'
        Alignment = taLeftJustify
        TabOrder = 2
        object CubicRadioButton1: TLightRadioButton
          Left = 20
          Top = 32
          Width = 123
          Height = 17
          Hint =
            'TLightRadioButton - unit LightVcl.Visual.RadioButton'#13#10'A radio bu' +
            'tton that resizes its width to fit its caption, like a TLabel (A' +
            'utoSize).'
          Caption = 'CubicRadioButton'
          TabOrder = 0
          AutoSize = True
        end
        object CubicCheckBox1: TLightCheckBox
          Left = 20
          Top = 60
          Width = 108
          Height = 17
          Hint =
            'TLightCheckBox - unit LightVcl.Visual.CheckBox'#13#10'A check box that ' +
            'resizes its width to fit its caption, like a TLabel (AutoSize).'
          Caption = 'CubicCheckBox'
          TabOrder = 1
          AutoSize = True
        end
      end
      object StatusBar: TcubicStatusBar
        Left = 0
        Top = 481
        Width = 881
        Height = 19
        Hint =
          'TcubicStatusBar - unit LightVcl.Visual.StatusBar'#13#10'A status bar th' +
          'at accepts other controls inside it. It starts with SimplePanel ' +
          'on.'
        Panels = <>
        SimplePanel = True
        SimpleText = 'CubicStatusBar'
      end
      object GroupBox: TCubicGroupBox
        Left = 355
        Top = 87
        Width = 185
        Height = 221
        Hint =
          'TCubicGroupBox - unit LightVcl.Visual.GroupBox'#13#10'A group box with ' +
          'a bold caption (BoldCaption).'
        Caption = 'Spin editors'
        TabOrder = 4
        object FloatSpinEdit: TLightFloatSpinEdit
          Left = 29
          Top = 39
          Width = 78
          Height = 21
          Hint =
            'TLightFloatSpinEdit - unit LightVcl.Visual.FloatSpinEdit'#13#10'A spin' +
            ' edit for real numbers: MinValue, MaxValue, Increment and the nu' +
            'mber of Decimals shown.'
          MinValue = -10.000000000000000000
          MaxValue = 10.000000000000000000
          Increment = 0.100000000000000000
          Decimals = 2
          ShowHint = True
          Enabled = True
          TabOrder = 0
        end
        object SpinEditSplit: TCubicSpinEditSplit
          AlignWithMargins = True
          Left = 29
          Top = 158
          Width = 133
          Height = 25
          Hint =
            'TCubicSpinEditSplit - unit LightVcl.Visual.SpinEdit'#13#10'A spin edit ' +
            'with a label in front and a label after it (Caption1, Caption2),' +
            ' in one panel that resizes to fit the text.'
          BevelOuter = bvNone
          Caption = 'SpinEditSplit'
          ParentBackground = False
          ParentColor = True
          ShowCaption = False
          TabOrder = 1
          Spin.AlignWithMargins = True
          Spin.Left = 65
          Spin.Top = 0
          Spin.Width = 50
          Spin.Height = 25
          Spin.Margins.Top = 0
          Spin.Margins.Bottom = 0
          Spin.Align = alLeft
          Spin.MaxValue = 10
          Spin.MinValue = 0
          Spin.TabOrder = 0
          Spin.Value = 0
          Caption1 = 'Front label'
          Caption2 = '%'
          Value = 0
        end
        object SpinEdit: TCubicSpinEdit
          Left = 29
          Top = 77
          Width = 78
          Height = 24
          Hint =
            'TCubicSpinEdit - unit LightVcl.Visual.SpinEdit'#13#10'A TSpinEdit that' +
            ' checks the typed value: outside MinValue..MaxValue it turns ora' +
            'nge and does not fire OnChange.'
          MaxValue = 0
          MinValue = 0
          TabOrder = 2
          Value = 0
        end
        object SpinEditD: TCubicSpinEditD
          Left = 29
          Top = 115
          Width = 78
          Height = 24
          Hint =
            'TCubicSpinEditD - unit LightVcl.Visual.SpinEditDelayed'#13#10'A TSpinE' +
            'dit with an extra OnChanged event that fires a short Delay after' +
            ' the user stops changing the value.'
          MaxValue = 0
          MinValue = 0
          TabOrder = 3
          Value = 0
        end
      end
      object ListBox: TCubicListBox
        Left = 577
        Top = 95
        Width = 185
        Height = 97
        Hint =
          'TCubicListBox - unit LightVcl.Visual.ListBox'#13#10'A list box that sho' +
          'ws the item under the mouse as its hint. Also: OnChange event, l' +
          'oad and save to file, remove duplicates and empty lines, delete ' +
          'on the Del key.'
        ItemHeight = 15
        Items.Strings = (
          'ListBox:'
          ' Item1'
          ' Item2'
          ' Item3')
        ScrollWidth = 6
        TabOrder = 5
        HintDefault =
          'TCubicListBox - unit LightVcl.Visual.ListBox'#13#10'A list box that sho' +
          'ws the item under the mouse as its hint. Also: OnChange event, l' +
          'oad and save to file, remove duplicates and empty lines, delete ' +
          'on the Del key.'
      end
    end
    object tabText: TTabSheet
      Caption = 'Text'
      ImageIndex = 2
      object CMinimalLabel: TMinimalPathLabel
        Left = 22
        Top = 36
        Width = 112
        Height = 13
        Hint =
          'TMinimalPathLabel - unit LightVcl.Visual.MinimalPathLabel'#13#10'A lab' +
          'el that cuts the middle of a path that does not fit. The full pa' +
          'th is shown below.'
        AutoSize = False
        Caption = 'c:\...\Downloads\'
        ParentShowHint = False
        ShowHint = True
        CaptionMin = 'c:\Users\Public\Downloads\'
      end
      object ScrollBox: TCubicScrollBox
        Left = 22
        Top = 121
        Width = 341
        Height = 247
        Hint =
          'TCubicScrollBox - unit LightVcl.Visual.ScrollBox'#13#10'A scroll box wi' +
          'th events for vertical and horizontal scrolling. It can list its' +
          ' child controls from top to bottom (FirstControl, NextControl).'
        TabOrder = 0
        object RichEdit: TCubicRichEdit
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 331
          Height = 237
          Hint =
            'TCubicRichEdit - unit LightVcl.Visual.RichEdit'#13#10'A TRichEdit with ' +
            'an OnVScroll event, ScrollToBottom, GetCurrentLine and GetFirstV' +
            'isibleLine.'
          Align = alClient
          Font.Charset = ANSI_CHARSET
          Font.Color = clWindowText
          Font.Height = -12
          Font.Name = 'Segoe UI'
          Font.Style = []
          Lines.Strings = (
            'Cubic RichEdit')
          ParentFont = False
          TabOrder = 0
        end
      end
      object pnlRichEditResize: TPanel
        Left = 379
        Top = 121
        Width = 193
        Height = 97
        BevelOuter = bvNone
        Caption = 'Autoresizable rich edit'
        ParentBackground = False
        ParentColor = True
        TabOrder = 1
        object RichEditResize1: TRichEditResize
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 187
          Height = 91
          Hint =
            'TRichEditResize - unit LightVcl.Visual.RichEditResize'#13#10'A rich ed' +
            'it that grows in height as lines are added, instead of showing ' +
            'a vertical scroll bar (MinHeight).'
          Font.Charset = ANSI_CHARSET
          Font.Color = clWindowText
          Font.Height = -12
          Font.Name = 'Segoe UI'
          Font.Style = []
          Lines.Strings = (
            'TRichEditResize'
            'Expnads as you add lines to it')
          ParentFont = False
          TabOrder = 0
          MinHeight = 50
        end
      end
      object Memo: TLightMemo
        Left = 593
        Top = 124
        Width = 185
        Height = 91
        Hint =
          'TLightMemo - unit LightVcl.Visual.Memo'#13#10'A memo with Ctrl+A to sel' +
          'ect all, insert or overwrite mode, sort lines, search, remove em' +
          'pty lines and automatic show or hide of the scroll bar.'
        HideSelection = False
        Lines.Strings = (
          'Memo text')
        TabOrder = 2
        TypeMode = tmInsert
      end
      object LabelEdit: TCubicLabelEdit
        Left = 190
        Top = 27
        Width = 121
        Height = 23
        Hint =
          'TCubicLabelEdit - unit LightVcl.Visual.LabelEdit'#13#10'A labeled edit ' +
          'with an OnPressEnter event. With CheckFileExistence it turns gre' +
          'en for an existing file and red for a missing one.'
        EditLabel.Width = 50
        EditLabel.Height = 15
        EditLabel.Caption = 'LabelEdit'
        TabOrder = 3
        Text = ''
      end
      object CubicEdit: TLightEdit
        Left = 190
        Top = 59
        Width = 121
        Height = 23
        Hint =
          'TLightEdit - unit LightVcl.Visual.Edit'#13#10'A TEdit with an OnPressEn' +
          'ter event. With CheckFileExistence or CheckDirExistence it turns' +
          ' red when the file or folder does not exist.'
        TabOrder = 4
        Text = 'CubicEdit'
      end
      object Panel1: TPanel
        Left = 382
        Top = 224
        Width = 396
        Height = 101
        TabOrder = 5
        object DropDownSearchBox: TLightDownSearch
          AlignWithMargins = True
          Left = 4
          Top = 4
          Width = 388
          Height = 23
          Hint =
            'TLightDownSearch - unit LightVcl.Visual.DropDownSearch'#13#10'A search ' +
            'box with auto-suggest: as you type, a drop-down list shows only ' +
            'the matching words.'
          Align = alTop
          TabOrder = 0
          TextHint = 'Search...'
          OnEndSearch = DropDownSearchBoxEndSearch
        end
      end
    end
    object TabSheet4: TTabSheet
      Caption = 'String grids'
      ImageIndex = 3
      object CubicSplitter: TCubicSplitter
        Left = 0
        Top = 132
        Width = 881
        Height = 8
        Cursor = crVSplit
        Hint =
          'TCubicSplitter - unit LightVcl.Visual.Splitter'#13#10'A splitter like t' +
          'he VCL TSplitter, but MinSize defaults to 1 pixel instead of 30,' +
          ' so a panel can be dragged almost closed.'
        Align = alTop
        ResizeStyle = rsUpdate
      end
      object BaseStrGrid1: TBaseStrGrid
        AlignWithMargins = True
        Left = 3
        Top = 143
        Width = 875
        Height = 175
        Hint =
          'TBaseStrGrid - unit LightVcl.Visual.StringGridBase'#13#10'A string grid' +
          ' with a colored row cursor, find, move and delete of rows and co' +
          'lumns, auto-resize of columns, and an optional hint with the cel' +
          'l content (MouseContentHints).'
        Align = alTop
        DefaultColWidth = 80
        DefaultRowHeight = 15
        DoubleBuffered = True
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goDrawFocusSelected, goColSizing, goRowMoving, goRowSelect, goThumbTracking]
        ParentDoubleBuffered = False
        ParentShowHint = False
        ShowHint = True
        TabOrder = 0
        CursorTextColor = clYellow
        ColorCursor = clNavy
        CursorPosition = 1
        AutoRowHeight = False
        LargeColumn = 0
      end
      object EnhStrGrid1: TEnhStrGrid
        AlignWithMargins = True
        Left = 3
        Top = 3
        Width = 875
        Height = 126
        Hint =
          'TEnhStrGrid - unit LightVcl.Visual.StringGrid'#13#10'A TBaseStrGrid tha' +
          't adds sorting (Shift+click a header), highlight of a text, a cu' +
          'stom cell editor (OnEndEdit), save to disk and copy as CSV or to' +
          ' the clipboard.'
        Align = alTop
        DefaultColWidth = 80
        DefaultRowHeight = 15
        DoubleBuffered = True
        DrawingStyle = gdsGradient
        Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goDrawFocusSelected, goColSizing, goRowMoving, goRowSelect, goThumbTracking]
        ParentDoubleBuffered = False
        ParentShowHint = False
        ShowHint = True
        TabOrder = 1
        CursorTextColor = clYellow
        ColorCursor = clNavy
        CursorPosition = 1
        AutoRowHeight = False
        LargeColumn = 0
      end
    end
    object TabSheet5: TTabSheet
      Caption = 'Composite controls'
      ImageIndex = 4
      object ToolBox: TToolBox
        AlignWithMargins = True
        Left = 99
        Top = 9
        Width = 683
        Height = 120
        Hint =
          'TToolBox - unit LightVcl.Visual.ToolBox'#13#10'A panel that works as a ' +
          'tool box: drag it around by its top bar and close it with the X' +
          ' button.'
        Margins.Left = 99
        Margins.Top = 9
        Margins.Right = 99
        Margins.Bottom = 9
        TopCaption = ' Tool box'
        CloseButton.Left = 656
        CloseButton.Top = 0
        CloseButton.Width = 22
        CloseButton.Height = 20
        CloseButton.Hint = 'Close'
        CloseButton.Anchors = [akTop, akRight]
        CloseButton.Caption = 'X'
        CloseButton.TabOrder = 0
        TopBar.Left = 1
        TopBar.Top = 1
        TopBar.Width = 677
        TopBar.Height = 18
        TopBar.Cursor = crHandPoint
        TopBar.Align = alTop
        TopBar.AutoSize = False
        TopBar.Caption = ' Tool box'
        TopBar.Color = clNavy
        TopBar.Font.Charset = DEFAULT_CHARSET
        TopBar.Font.Color = clWhite
        TopBar.Font.Height = -12
        TopBar.Font.Name = 'Segoe UI'
        TopBar.Font.Style = [fsBold]
        TopBar.ParentColor = False
        TopBar.ParentFont = False
        TopBar.Transparent = False
        TopBar.Layout = tlCenter
        Align = alTop
        BevelKind = bkTile
        ParentColor = True
        ShowCaption = False
        TabOrder = 0
        ExplicitWidth = 300
        DesignSize = (
          679
          116)
      end
      object ValueListEditor: TCubicValueListEditor
        AlignWithMargins = True
        Left = 99
        Top = 211
        Width = 683
        Height = 116
        Hint =
          'TCubicValueListEditor - unit LightVcl.Visual.LstEditor'#13#10'A TValueL' +
          'istEditor that can save its rows to a file, load them back, and ' +
          'clear all rows.'
        Margins.Left = 99
        Margins.Top = 9
        Margins.Right = 99
        Margins.Bottom = 9
        Align = alTop
        TabOrder = 1
        ExplicitTop = 210
        ColWidths = (
          150
          527)
      end
      object MsgDispatcher: TMsgDispatcher
        AlignWithMargins = True
        Left = 99
        Top = 147
        Width = 683
        Height = 46
        Hint =
          'TMsgDispatcher - unit LightVcl.Visual.MsgDispatcher'#13#10'A notificati' +
          'on bar: shows queued messages one by one, each for a time based ' +
          'on its word count, with optional sound, a Mute and a Close butto' +
          'n.'
        Margins.Left = 99
        Margins.Top = 9
        Margins.Right = 99
        Margins.Bottom = 9
        Align = alTop
        Anchors = [akLeft, akTop, akRight, akBottom]
        BevelInner = bvLowered
        Caption = 'MsgDispatcher'
        ShowCaption = False
        TabOrder = 2
      end
    end
    object TabSheet6: TTabSheet
      Caption = 'Wizards'
      ImageIndex = 5
      object ProxyList1: TProxyList
        Left = 14
        Top = 18
        Width = 521
        Height = 503
        Hint =
          'TProxyList - unit LightVcl.Visual.ProxyList'#13#10'A ready-made group b' +
          'ox where the user chooses the connection type (direct, gateway ' +
          'or proxy list) and edits and saves the proxy list.'
        Caption = 'Proxy settings'
        DoubleBuffered = True
        ParentDoubleBuffered = False
        TabOrder = 0
      end
      object AssociateFileExt1: TAssociateFileExt
        Left = 546
        Top = 28
        Width = 174
        Height = 129
        Hint =
          'TAssociateFileExt - unit LightVcl.Visual.AssociateExt'#13#10'A ready-ma' +
          'de group box with buttons that associate the application with a' +
          ' file extension (FileType) or remove the association, for the cu' +
          'rrent user or for all users.'
        Caption = 'Associate with...'
        DoubleBuffered = True
        ParentDoubleBuffered = False
        TabOrder = 1
        FileType = '.txt'
        AssocName = 'Demo Application'
      end
    end
    object TabSheet7: TTabSheet
      Caption = 'I/O'
      ImageIndex = 6
      object lblMinimalLabel: TMinimalPathLabel
        AlignWithMargins = True
        Left = 98
        Top = 135
        Width = 152
        Height = 15
        Hint =
          'TMinimalPathLabel - unit LightVcl.Visual.MinimalPathLabel'#13#10'A lab' +
          'el that cuts the middle of a path that does not fit. The full pa' +
          'th is shown below.'
        Caption = 'c:\...\MinimalPathLabel.pas'
        Color = 16773601
        ParentColor = False
        ParentShowHint = False
        ShowHint = True
        Transparent = False
        CaptionMin = 
          'c:\Projects\LightSaber\Demo\Tester All Visual Controls\MinimalPa' +
          'thLabel.pas'
      end
      object Label4: TLabel
        Left = 99
        Top = 80
        Width = 648
        Height = 45
        Caption = 
          'When displaying a path, truncates the middle of the text if the ' +
          'entire path cannot fit into the visible area of the control.'#13#10'  ' +
          'It ONLY works with filenames and paths because of MinimizeName!'#13 +
          #10'  If ShowFullTextAsHint is true then the entire text will be sh' +
          'own into the Hint.'
      end
      object FreeDiskSpace1: TFreeDiskSpace
        Left = 318
        Top = 258
        Width = 267
        Height = 103
        Hint =
          'TFreeDiskSpace - unit LightVcl.Visual.FreeDiskSpace'#13#10'A scroll box' +
          ' that shows a bar with the free space of each drive. Move the mo' +
          'use over a bar to see the free GB.'
        TabOrder = 0
      end
      object PathEdit: TlightPathEdit
        AlignWithMargins = True
        Left = 99
        Top = 9
        Width = 683
        Height = 42
        Hint =
          'TlightPathEdit - unit LightVcl.Visual.PathEdit'#13#10'An edit box where' +
          ' the user types or browses for a file or folder path, with butto' +
          'ns to apply, create the folder and open it in Explorer.'
        Margins.Left = 99
        Margins.Top = 9
        Margins.Right = 99
        Margins.Bottom = 9
        Align = alTop
        Caption = 'PathEdit'
        TabOrder = 1
      end
      object Panel2: TPanel
        Left = 14
        Top = 168
        Width = 185
        Height = 329
        Caption = 'Panel2'
        TabOrder = 2
        object CubicFilterBox1: TLightFilterBox
          AlignWithMargins = True
          Left = 4
          Top = 4
          Width = 177
          Height = 23
          Hint =
            'TLightFilterBox - unit LightVcl.Visual.FileFilter'#13#10'A TFilterCombo' +
            'Box (file mask filter) whose Change method is public, so code ca' +
            'n call it after it loads the controls from an INI file.'
          Align = alTop
          TabOrder = 0
        end
        object CubicDirListBox1: TLightDirListBox
          AlignWithMargins = True
          Left = 4
          Top = 33
          Width = 177
          Height = 120
          Hint =
            'TLightDirListBox - unit LightVcl.Visual.DirectoryListBox'#13#10'A dire' +
            'ctory list box that can show hidden and system folders, and show' +
            's a message instead of crashing on a folder it cannot open.'
          Align = alTop
          TabOrder = 1
        end
        object CubicFileList1: TLightFileList
          AlignWithMargins = True
          Left = 4
          Top = 159
          Width = 177
          Height = 166
          Hint =
            'TLightFileList - unit LightVcl.Visual.FileListBox'#13#10'A file list bo' +
            'x with extra selection methods and an OnChangeEx event. It shows' +
            ' the file under the mouse as its hint.'#13#10'Press the "Delete" key t' +
            'o delete the selected file from disk.'
          Align = alClient
          ItemHeight = 15
          TabOrder = 2
        end
      end
    end
    object TabSheet8: TTabSheet
      Caption = 'Graphics'
      ImageIndex = 7
      object FastQChart: TFastQChart
        Left = 29
        Top = 284
        Width = 209
        Height = 129
        Hint =
          'TFastQChart - unit LightVcl.Visual.GraphChart'#13#10'A fast chart drawn' +
          ' on a TImage: plots one or more data series as dots, lines, bars' +
          ' or whiskers.'
      end
      object Label1: TLabel
        Left = 28
        Top = 10
        Width = 110
        Height = 15
        Caption = 'Cationed Thumbnail'
      end
      object Label3: TLabel
        Left = 28
        Top = 265
        Width = 62
        Height = 15
        Caption = 'FastQChart'
      end
      object CationedThumbnail: TLightCaptionThumbnail
        AlignWithMargins = True
        Left = 28
        Top = 24
        Width = 209
        Height = 95
        Hint =
          'TLightCaptionThumbnail - unit LightVcl.Visual.CaptionedThumb'#13#10'A ' +
          'panel that shows the thumbnail of an image and draws a caption o' +
          'ver it.'
        Caption = 'CationedThumbnail'
        TabOrder = 0
      end
      object GradPanel1: TGradPanel
        Left = 28
        Top = 140
        Width = 209
        Height = 93
        Hint =
          'TGradPanel - unit LightVcl.Visual.GradientPanel'#13#10'A TPanel filled ' +
          'with a gradient from Color1 to Color2 (ShowGradient).'
        Caption = 'Gradient Panel'
        TabOrder = 1
        object Label2: TLabel
          Left = 64
          Top = 44
          Width = 82
          Height = 15
          Caption = 'Gradient Panel'
        end
      end
    end
    object TabSheet9: TTabSheet
      Caption = 'Others'
      ImageIndex = 8
      object TimeLine: TTimeLine
        Left = 256
        Top = 103
        Width = 400
        Height = 35
        Hint =
          'TTimeLine - unit LightVcl.Visual.TimeLine'#13#10'A timeline bar like in' +
          ' a video player: click the bar to change the position. A marker ' +
          '(^) can show one position (MarkerPos).'
        BevelOuter = bvNone
        DoubleBuffered = True
        ParentDoubleBuffered = False
        TabOrder = 0
        MarkerPos = 0
        Progress.Left = 0
        Progress.Top = 0
        Progress.Width = 400
        Progress.Height = 17
        Progress.Align = alTop
        Progress.Max = 120
        Progress.Position = 22
        Progress.Smooth = True
        Progress.MarqueeInterval = 100
        Progress.TabOrder = 0
      end
      object CreationOrder_Test: TCreationOrderTest
        Left = 256
        Top = 204
        Width = 379
        Height = 45
        Hint =
          'TCreationOrderTest - unit LightVcl.Visual.CreationOrderTester'#13#10'A' +
          ' test control for experiments with the creation order (construct' +
          'or, CreateWnd) of a custom control that holds child controls.'
        Caption = 'Create'
        ShowCaption = False
        TabOrder = 1
        Button.Left = 1
        Button.Top = 1
        Button.Width = 75
        Button.Height = 43
        Button.Align = alLeft
        Button.Caption = 'SOMETHING'
        Button.Font.Charset = DEFAULT_CHARSET
        Button.Font.Color = clWindowText
        Button.Font.Height = -27
        Button.Font.Name = 'Segoe UI'
        Button.Font.Style = []
        Button.ParentFont = False
        Button.TabOrder = 0
      end
      object btnTray: TButton
        Left = 256
        Top = 290
        Width = 190
        Height = 27
        Hint =
          'TCubicTrayIcon - unit LightVcl.Visual.TrayIcon'#13#10'Hides the window ' +
          'and shows an icon in the tray. The window comes back after 3 sec' +
          'onds, or when you click the icon. A maximized window comes back ' +
          'maximized.'
        Caption = 'To the tray for 3 seconds'
        TabOrder = 2
        OnClick = btnTrayClick
      end
      object btnMinimize: TButton
        Left = 256
        Top = 325
        Width = 190
        Height = 27
        Hint =
          'AppData.Minimize and AppData.Restore - unit LightVcl.Visual.AppD' +
          'ata'#13#10'Minimizes the program. The window comes back after 3 second' +
          's. A maximized window comes back maximized.'
        Caption = 'Minimize for 3 seconds'
        TabOrder = 3
        OnClick = btnMinimizeClick
      end
    end
    object tabStatusBar: TTabSheet
      Caption = 'StatusBarSlide'
      ImageIndex = 8
      object btnNotice: TButton
        Left = 16
        Top = 16
        Width = 160
        Height = 27
        Hint =
          'Shows one notice. It stays 30 seconds: 3 turns of 10 secon' +
          'ds.'
        Caption = 'One notice'
        TabOrder = 0
        OnClick = btnNoticeClick
      end
      object btnNotices3: TButton
        Left = 16
        Top = 50
        Width = 160
        Height = 27
        Hint =
          'Sends 3 notices at the same moment. Each one is open for 1' +
          '0 seconds, the last one for 30.'
        Caption = '3 at once'
        TabOrder = 1
        OnClick = btnNotices3Click
      end
      object btnNotices20: TButton
        Left = 16
        Top = 84
        Width = 160
        Height = 27
        Hint =
          'Sends 20 notices at the same moment. The first one opens, ' +
          'number 2 to 10 are skipped, the last 10 get short turns.'
        Caption = '20 at once'
        TabOrder = 2
        OnClick = btnNotices20Click
      end
      object btnKinds: TButton
        Left = 16
        Top = 118
        Width = 160
        Height = 27
        Hint =
          'Sends an info, a warning and an error, each in its own col' +
          'our.'
        Caption = 'Warning and error'
        TabOrder = 3
        OnClick = btnKindsClick
      end
      object btnLongText: TButton
        Left = 16
        Top = 152
        Width = 160
        Height = 27
        Hint =
          'Sends a notice that is too long for the bar, with a line b' +
          'reak and the sign &. The tooltip of its panel shows all of' +
          ' it.'
        Caption = 'Long text'
        TabOrder = 4
        OnClick = btnLongTextClick
      end
      object btnThread: TButton
        Left = 16
        Top = 186
        Width = 160
        Height = 27
        Hint =
          'Sends a notice from a thread that is not the main thread.'
        Caption = 'From a thread'
        TabOrder = 5
        OnClick = btnThreadClick
      end
      object btnBlocked: TButton
        Left = 192
        Top = 16
        Width = 160
        Height = 27
        Hint =
          'Sends 2 notices, then blocks the program for 5 seconds. Up' +
          'date paints the first one before the block.'
        Caption = 'Blocked program'
        TabOrder = 6
        OnClick = btnBlockedClick
      end
      object btnProgress: TButton
        Left = 192
        Top = 50
        Width = 160
        Height = 27
        Hint =
          'Shows a progress line whose number grows with every click.' +
          ' The area hides itself 60 seconds after the last line.'
        Caption = 'Progress'
        TabOrder = 7
        OnClick = btnProgressClick
      end
      object btnPin: TButton
        Left = 192
        Top = 84
        Width = 160
        Height = 27
        Hint =
          'Keeps the progress area on the bar until you click on Hide' +
          ' the progress.'
        Caption = 'Pin the progress'
        TabOrder = 8
        OnClick = btnPinClick
      end
      object btnHideProgress: TButton
        Left = 192
        Top = 118
        Width = 160
        Height = 27
        Hint =
          'Hides the progress area at once, also when it is pinned.'
        Caption = 'Hide the progress'
        TabOrder = 9
        OnClick = btnHideProgressClick
      end
      object btnBackground: TButton
        Left = 192
        Top = 152
        Width = 160
        Height = 27
        Hint =
          'Changes the background text. You see it only while no noti' +
          'ce is on the bar.'
        Caption = 'Background text'
        TabOrder = 10
        OnClick = btnBackgroundClick
      end
      object btnSkin: TButton
        Left = 192
        Top = 186
        Width = 160
        Height = 27
        Hint =
          'Loads the skin Windows10Dark from the Delphi 13 styles folder.'
        Caption = 'Dark skin'
        TabOrder = 11
        OnClick = btnSkinClick
      end
    end
  end
  object StatusBarSlide: TStatusBarSlide
    Left = 0
    Top = 513
    Width = 895
    Height = 23
    Hint = 'TStatusBarSlide - unit LightVcl.Visual.StatusBarSlide'
    SimpleText = 'TStatusBarSlide - test it on the page StatusBarSlide'
  end
  object CountDown: TLightCountDown
    Left = 636
    Top = 408
  end
  object CubicTimer: TCubicTimer
    Left = 802
    Top = 408
  end
  object CubicTrayIcon: TCubicTrayIcon
    OnClick = CubicTrayIconClick
    Left = 719
    Top = 408
  end
end
