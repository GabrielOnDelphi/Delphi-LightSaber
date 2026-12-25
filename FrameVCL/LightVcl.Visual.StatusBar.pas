UNIT LightVcl.Visual.StatusBar;


{=============================================================================================================
   2026.01
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Allows other controls to be inserted into it.
=============================================================================================================}
// todo: https://zarko-gajic.iz.hr/implementing-custom-hint-for-each-panel-on-a-status-bar/#more-640

INTERFACE

USES
  System.Classes, Vcl.Controls, Vcl.ComCtrls;

TYPE
  TcubicStatusBar = class(TStatusBar)
  public
    constructor Create(AOwner: TComponent); override;
  published
    property SimplePanel default TRUE;     { The constructor sets TRUE. TStatusBar declares 'default False', and with that a FALSE set in the Object Inspector is not written to the DFM and comes back as TRUE }
  end;

procedure Register;

IMPLEMENTATION
{$WARN GARBAGE OFF}                                                                                {Silence the: 'W1011 Text after final END' warning }



procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TcubicStatusBar]);
end;


constructor TcubicStatusBar.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle := ControlStyle + [csAcceptsControls];
  SimplePanel:= TRUE;
end;


end.

