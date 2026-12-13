UNIT FrameLogDemo;

{=============================================================================================================
   2026.12.12
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Demo frame: one button per log level of AppData, plus a button that shows the log window.
   Hosted by the 'Log' tab of FormMain.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, Vcl.Controls, Vcl.Forms, Vcl.StdCtrls;

TYPE
  TFrameLog = class(TFrame)
    btnShowLog  : TButton;
    btnLogHint  : TButton;
    btnLogInfo  : TButton;
    btnLogVerb  : TButton;
    btnLogImpo  : TButton;
    btnLogWarn  : TButton;
    btnLogError : TButton;
    btnLogEmpty : TButton;
    btnLogBold  : TButton;
    procedure btnShowLogClick (Sender: TObject);
    procedure btnLogHintClick (Sender: TObject);
    procedure btnLogInfoClick (Sender: TObject);
    procedure btnLogVerbClick (Sender: TObject);
    procedure btnLogImpoClick (Sender: TObject);
    procedure btnLogWarnClick (Sender: TObject);
    procedure btnLogErrorClick(Sender: TObject);
    procedure btnLogEmptyClick(Sender: TObject);
    procedure btnLogBoldClick (Sender: TObject);
  end;


IMPLEMENTATION {$R *.dfm}

USES
  LightVcl.Visual.AppData;



procedure TFrameLog.btnShowLogClick(Sender: TObject);
begin
  AppData.PopUpLogWindow;
end;


procedure TFrameLog.btnLogHintClick(Sender: TObject);
begin
  AppData.LogHint ('LogHint');
end;

procedure TFrameLog.btnLogInfoClick(Sender: TObject);
begin
  AppData.LogInfo ('LogInfo');
end;

procedure TFrameLog.btnLogVerbClick(Sender: TObject);
begin
  AppData.LogVerb ('LogVerb');
end;

procedure TFrameLog.btnLogImpoClick(Sender: TObject);
begin
  AppData.LogImpo ('LogImpo');
end;

procedure TFrameLog.btnLogWarnClick(Sender: TObject);
begin
  AppData.LogWarn ('LogWarn');
end;

procedure TFrameLog.btnLogErrorClick(Sender: TObject);
begin
  AppData.LogError('LogError');
end;

procedure TFrameLog.btnLogBoldClick(Sender: TObject);
begin
  AppData.LogBold ('LogBold');
end;

procedure TFrameLog.btnLogEmptyClick(Sender: TObject);
begin
  AppData.LogEmptyRow;
end;


end.
