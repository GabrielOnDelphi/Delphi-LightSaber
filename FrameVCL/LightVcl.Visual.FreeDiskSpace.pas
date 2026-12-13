UNIT LightVcl.Visual.FreeDiskSpace;

{=============================================================================================================
   Gabriel Moraru
   2026.12
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------

  A scroll box that shows a bar with the free space of each drive.
  Move the mouse over a bar to see the free GB.

  Note:
     Don't set 'Parent:= Owner' in constructor.
     http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create
     http://stackoverflow.com/questions/56859524/where-to-initialize-subcomponent-parent
=============================================================================================================}

INTERFACE

USES
   System.Classes, System.SysUtils,
   Vcl.Forms, Vcl.StdCtrls, Vcl.Graphics, Vcl.Controls, Vcl.ComCtrls;

TYPE
 TFreeDiskSpace= class(TScrollBox)
  private
    HeaderLabel: TLabel;
    DriveLabels: array of TLabel;
    ProgressBars: array of TProgressBar;
    DriveNumbers: array of Byte;            // Stores the drive number (3=C, 4=D, etc.) for each entry
    procedure setUpControls;
  protected
    procedure CreateWnd; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor  Destroy; override;
    function DriveCount: Integer;
 end;


procedure Register;



IMPLEMENTATION
{$R LightVcl.Visual.FreeDiskSpace.res}

USES LightCore, LightCore.Types, LightCore.Win.IO;



{ Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create }
constructor TFreeDiskSpace.Create(AOwner: TComponent);
VAR
  CurDrive: Byte;
  Index: Integer;
begin
 inherited Create(AOwner);

 Width := 300;
 Height:= 100;

 { Create header label - will be freed by the Parent control (Self) }
 HeaderLabel:= TLabel.Create(Self);
 HeaderLabel.Parent:= Self;

 //ToDo: re-create the labels and progress bars when the DriveCount changes (drive removed/added to the system)
 if not (csDesigning in ComponentState) then
  begin
   { First pass: count valid drives. Drive 0=Current, 1=A, 2=B, 3=C, etc. We skip A and B (floppy drives). }
   Index:= 0;
   for CurDrive:= 3 to 26 DO
    if DiskInDrive(CurDrive)        { Note: THIS IS VERY SLOW IF THE DISK IS NOT IN DRIVE! }
    then Inc(Index);

   { Allocate arrays }
   SetLength(DriveLabels, Index);
   SetLength(ProgressBars, Index);
   SetLength(DriveNumbers, Index);

   { Second pass: create controls for each valid drive }
   Index:= 0;
   for CurDrive:= 3 to 26 DO
    if DiskInDrive(CurDrive) then
     begin
      DriveNumbers[Index]:= CurDrive;

      DriveLabels[Index]:= TLabel.Create(Self);
      DriveLabels[Index].Parent:= Self;

      ProgressBars[Index]:= TProgressBar.Create(Self);
      ProgressBars[Index].Parent:= Self;

      Inc(Index);
     end;
  end;

 setUpControls;
end;


{ Positions, sizes and texts of the child controls.
  Called from the constructor, not from CreateWnd: VCL scales a form and all its children to the monitor's PPI before any window exists (TControl.ChangeScale).
  A size written in CreateWnd would land after that scaling and stay at its 96 PPI value.
  None of these setters needs a window: a TLabel measures its caption on the screen DC, and TProgressBar.SetPosition only stores the value until the window exists. }
procedure TFreeDiskSpace.setUpControls;
VAR
  i: Integer;
  CurDrive: Byte;
  LastBottom: Integer;
  DriveLetter: string;
begin
 { Configure header label }
 HeaderLabel.Caption:= 'Free disk space:';
 HeaderLabel.Left   := 1;
 HeaderLabel.Top    := 2;
 HeaderLabel.Font.Style:= [fsBold];

 LastBottom:= 20;

 { Configure each drive's label and progress bar. Empty at design time: the constructor creates no drive controls then }
 for i:= 0 to High(DriveLabels) DO
  begin
   CurDrive:= DriveNumbers[i];
   DriveLetter:= Chr(Ord('A') + CurDrive - 1) + ':';

   { Configure drive label }
   DriveLabels[i].Caption:= DriveLetter;
   DriveLabels[i].Left   := 4;
   DriveLabels[i].Top    := LastBottom + 10;

   { Configure progress bar }
   ProgressBars[i].Top    := LastBottom + 10;
   ProgressBars[i].Left   := 20;
   ProgressBars[i].Height := 14;
   ProgressBars[i].Width  := 270;
   ProgressBars[i].ShowHint:= TRUE;          { Anchors: see CreateWnd }

   { Calculate and display free space percentage. Guard against DiskSize < 1 to prevent "invalid floating point op" }
   if DiskSize(CurDrive) < 1
   then ProgressBars[i].Position:= 0
   else ProgressBars[i].Position:= Round(DiskFree(CurDrive) * 100 / DiskSize(CurDrive));

   ProgressBars[i].Hint:=
        '[Drive '+ DriveLetter + ']   '
        + Real2Str(DiskFree(CurDrive) / GB, 2) + 'GB of '
        + Real2Str(DiskSize(CurDrive) / GB, 1) + 'GB free.';

   LastBottom:= ProgressBars[i].Top + ProgressBars[i].Height;
  end;
end;


{ The anchors go here, not in setUpControls: TControl.UpdateAnchorRules records the parent's size as the reference for the right edge.
  With a window, that is the client area; without one, the outer Width (TWinControl.UpdateControlOriginalParentSize), which includes the border, so the bars would come out 4 px narrower.
  Setting the same anchors again on a RecreateWnd does nothing (TControl.SetAnchors). Sizes are not set here: see setUpControls. }
procedure TFreeDiskSpace.CreateWnd;
begin
 inherited CreateWnd;
 for VAR Bar in ProgressBars DO
   Bar.Anchors:= [akLeft, akRight, akTop];
end;



destructor TFreeDiskSpace.Destroy;
begin
 { Child controls (labels, progressbars) are owned by Self and freed automatically }
 inherited Destroy;
end;


function TFreeDiskSpace.DriveCount: Integer;
begin
 Result:= Length(DriveLabels);
end;








procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TFreeDiskSpace]);
end;


end.
