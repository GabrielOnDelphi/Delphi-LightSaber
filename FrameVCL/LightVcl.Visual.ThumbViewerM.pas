UNIT LightVcl.Visual.ThumbViewerM;                                                                            {Multithreaded}

{=============================================================================================================
   Gabriel Moraru
   2026.12.25
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
  v4 MultiThreaded

  Features:
    Create thumbnails in a separate thread
    Realtime loading - Show thumbs as soon as they are generated
    Customizable cell spacing
    Load BMPs at original size
    Customizable thumb size

  How to use it:
    The user needs to assign a progressbar to it.
    Use LoadFolders to load all images in a folder. This will Clear the content first.
    Use AddFile to load additional images.
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, System.SysUtils, Winapi.Messages, System.Classes, Vcl.Graphics, Vcl.Grids, Vcl.ComCtrls, Vcl.Controls,
  LightVcl.Graph.Loader.Thread, LightCore.Colors, LightVcl.Graph.Bitmap, LightVcl.Graph.Resize, LightCore.Graph.ResizeParams;

TYPE
  ThumbPtr = ^TThumb;                                                                              { The record also contains the BMP thumb }
  TThumb   = record
   FileName   : string;
   BMP        : TBitMap;
   //BkgColor   : TColor;                                                                          {ToDo: Implement background color - Highlight images with resolution smaller than threshold in gray and higher than threshold in green }
  END;


  TThumbList= class(TList)                                                                         { A list of Thumb records. Each record contains a filename and a bitmap }
   private
   protected
    procedure setRecord(index: Integer; Pointer: ThumbPtr);
    function  getRecord(index: Integer): ThumbPtr;
    procedure ReleaseBitmap(const Index: Integer);                                                 { UNUSED }{ Release the cache at specified position }
   public
    destructor Destroy;        override;
    procedure  Clear;          override;
    function  GetRamSize (Phumb: ThumbPtr): Int64;                                                 { Returns memory requirements for specified record }
    function  GetTotalRamSize: Int64;
    property  Phumbs[Index: Integer]: ThumbPtr read GetRecord write SetRecord; default;
  end;


  TCubicThumbs= class(TStringGrid){TBaseStrGrid}
  private
    FThumbReady: TNotifyEvent;
    FBkgThread: TBkgImgLoader;                                                                     { Worker thread }
    ThreadProgress: Integer;                                                                       { I increment this var every time the working thread finishes resizing an image }
    procedure stopWorker;
   protected
    procedure Resize;        override;
    procedure DrawCell(aCol, aRow: Longint; aRect: TRect; aState: TGridDrawState);  override;
    procedure TopLeftChanged;override;
    procedure CreateWnd;     override;
    function  getActiveItem: Integer;                                                              { Unused }{ Retuns the Index of the seleted thumb }
    procedure setActiveItem(CONST Index: Integer);                                                 { Unused }
  public
    ThumbList   : TThumbList;
    ThumbWidth  : Integer;
    ThumbHeight : Integer;
    CellSpacing : Integer;
    ResizeOpp   : TResizeOp;
    Progress    : TProgressBar;
    {INIT}
    constructor Create(AOwner: TComponent); override;
    destructor Destroy;                     override;
    procedure Clear;

    {METRICS}
    procedure SetCellSize;
    procedure SetThumbWidth  (CONST Width : integer);
    procedure SetThumbHeight (CONST Height: integer);
    procedure SetCellSpacing (CONST Value: integer);
    procedure ComputeCellCount;
    function  NecessaryRows: Integer;                                                              { Number of rows necessary to display all images }

    {ACESS}
    function  HasThumb       (CONST Index: Integer): Boolean;                                      { UNUSED }
    function  Thumb          (CONST Index: Integer): TThumb;                                       { UNUSED }
    function  GetPhumb       (CONST ACol, ARow: Integer): ThumbPtr;
    function  GetSelectedPhumb: ThumbPtr;                                                          { Get phumb for selected cell }
    function  SelectedFile: string;
    function  Cells2ListIndex(CONST ACol, ARow: Integer): Integer;
    procedure ListIndex2Cells(Index: Integer; OUT ACol, ARow: Integer);

    {LOAD}
    procedure LoadFolder     (CONST Dir: string);
    procedure AddPicture     (CONST FilePath: string);                                             { Renamed from LoadFromFile } { Append a single thumbnail at the end of an existing list of thumbnails }
    procedure AssignThumbsToCells;                                                                 { Refresh Grid }
    procedure WMThumbnailReady(var AMessage: TMessage); message WM_THUMBNAIL_NOTIFY;               { Receive message from worker thread }
    function  Statistics: string;
  published
    property OnThumbReady: TNotifyEvent read FThumbReady   write FThumbReady;
    property ActiveCell  : Integer      read getActiveItem write setActiveItem;                    { Unused }
  end;


procedure Register;


IMPLEMENTATION
{$WARN GARBAGE OFF}                                                                                {Silence the: 'W1011 Text after final END' warning }

USES LightCore, LightVcl.Common.System, LightCore.Math, LightCore.IO;







constructor TCubicThumbs.Create(AOwner: TComponent);
CONST TextHeight= 13;                                                                              { Picture's caption text height. Cannot access the canvas here so I use a constant }
begin
 inherited Create(AOwner);                                                                         // Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create
 Constraints.MinWidth := 60;
 Constraints.MinHeight:= 40;
 ThumbWidth    := 256;
 ThumbHeight   := round(ThumbWidth / 1.777) + TextHeight;                                          { 16:9 ratio = 1.7.  }
 CellSpacing   := 4;
 ResizeOpp     := roAutoDetect;
 ThumbList     := TThumbList.Create;
 { Zero the fixed rows/cols BEFORE Clear. SetFixedRows moves TopRow to 0 without scrolling, so Clear's "TopRow:= 0" does nothing.
   Otherwise TopRow:= 0 scrolls the window (TCustomGrid.TopLeftMoved), which needs a handle, and the control has no parent yet: EInvalidOperation "has no parent window".
   Clear sets RowCount/ColCount to 1, which forces both to 0 anyway. }
 FixedRows:= 0;
 FixedCols:= 0;
 Clear;
end;



procedure TCubicThumbs.CreateWnd;                                                                  { Note: this is called multiple times (for example on Resize) }
{ About constructors and CreateWnd:
      http://edn.embarcadero.com/article/20569
      http://stackoverflow.com/questions/582903/whats-the-difference-between-Creatend-and-Createindowhandle}
begin
 inherited CreateWnd;
 SetCellSize;
 //CreateWnd can be called more than once:  http://docs.embarcadero.com/products/rad_studio/delphiAndcpp2009/HelpUpdate2/EN/html/delphivclwin32/Controls_TWinControl_CreateWnd.html
end;



destructor TCubicThumbs.Destroy;
begin
 { Safely terminate background thread FIRST, while ThumbList is still alive.
   WaitFor can pump a Synchronize callback (worker error dialog) which dispatches a pending
   WM_THUMBNAIL_NOTIFY -> WMThumbnailReady -> ThumbList access. Freeing ThumbList first would AV there. }
 stopWorker;

 FreeAndNil(ThumbList);
 inherited
end;


{ Stops the worker thread (if any), waits for it and frees it }
procedure TCubicThumbs.stopWorker;
begin
 if Assigned(FBkgThread) then
  begin
   FBkgThread.Terminate;
   FBkgThread.WaitFor;
   FreeAndNil(FBkgThread);    { Its destructor also drains pending WM_THUMBNAIL_NOTIFY messages }
  end;
end;


{ Also stops the worker thread. Otherwise it would deliver the thumbnails of the old folder into the records added after this call. }
procedure TCubicThumbs.Clear;
begin
 stopWorker;
 ThumbList.Clear;                                                                                 { Free existing objects }
 ThreadProgress:= 0;
 TopRow:= 0;                                                                                       { Reset scrollbar }  { Necessary to make sure that the next line won't scroll the Self to the first line. This is futile since we will clear anyway the grid }
 RowCount:= 1;
 ColCount:= 1;
end;




{--------------------------------------------------------------------------------------------------
   IMPORT FILES
--------------------------------------------------------------------------------------------------}

{ Loads all images from a folder and generates thumbnails in a background thread.
  Clears any existing thumbnails first. Progress is reported via the assigned Progress bar.
  FolderContent is passed to FBkgThread which takes ownership and frees it when done. }
procedure TCubicThumbs.LoadFolder(CONST Dir: string);
VAR  FolderContent: TStringList;                                                                   { Freed by: FBkgThread }
     FileName: string;
     PThumb: ThumbPtr;
begin
 { CHECKS }
 if NOT DirectoryExists(Dir)
 then raise exception.Create('Path does not exist.');

 if Progress= NIL
 then raise exception.Create('The thumb viewer needs a progress bar');

 { Clear existing thumbnails first.
   Clear releases the previous worker (if any) BEFORE it empties ThumbList. Otherwise the old thread could still deliver thumbnails
   (via a pumped WM_THUMBNAIL_NOTIFY) into the NEW list. The thread destructor drains its pending notify messages. }
 Clear;

 { Discover files }
 FolderContent:= ListFilesOf(Dir, AllImg, TRUE, NOT DigSubdirectories);                            { Create records for all files in a folder. The thumbs ARE NOT yet created/ They are created on demand. }     { Freed by: FBkgThread }

 { Add rec to list }
 for FileName in FolderContent DO
   begin
    New(PThumb);
    PThumb^.FileName:= FileName;
    PThumb^.BMP:= NIL;                                                                              { The thumbs ARE NOT yet created/ They are created on demand. }
    ThumbList.Add(PThumb);
   end;

 { Recompute cells }
 ComputeCellCount;

 { Progress }
 Progress.Position:= 0;
 Progress.Max:= FolderContent.Count;

 { START WORKER THREAD }
 FBkgThread            := TBkgImgLoader.Create(Handle);
 FBkgThread.Priority   := tpLower;                                                                 { Set the priority to lower than normal }
 FBkgThread.FileList   := FolderContent;
 FBkgThread.Height:= ThumbHeight;
 FBkgThread.Width := ThumbWidth;
 FBkgThread.Start;

 { Generate thumbnails }
 AssignThumbsToCells;
end;



{ Appends a single thumbnail at the end of an existing list of thumbnails.
  Not multithreaded - the image is loaded and resized synchronously. }
procedure TCubicThumbs.AddPicture(CONST FilePath: string);
VAR
   PThumb: ThumbPtr;
   Resize: RResizeParams;
begin
 if (ThumbWidth <= 0) OR (ThumbHeight<= 0)
 then RAISE exception.Create('Invalid thumb size!');

 { Add rec to list }
 New(PThumb);
 PThumb^.FileName:= FilePath;
 PThumb^.BMP:= NIL;                                                                                { New() does NOT zero non-managed fields! Without this, if LoadAndStretch raises, the record sits in the list with a garbage BMP pointer -> AV in TThumbList.Clear }
 ThumbList.Add(PThumb);

 { Generate thumbnail. Same resize settings as TBkgImgLoader.ProcessFile, so the thumbnail stays inside its cell }
 Resize.Reset;
 Resize.ResizeOpp    := roFit;
 Resize.ResizePanoram:= TRUE;
 Resize.MaxWidth     := ThumbWidth;
 Resize.MaxHeight    := ThumbHeight;
 PThumb^.BMP:= LoadAndStretch(FilePath, Resize);                                                   { Returns NIL for unloadable images (placeholder is drawn) }

 { Note: do NOT touch ThreadProgress here. It is the worker thread's queue cursor;
   incrementing it for a synchronously-added picture shifts all subsequent
   worker thumbnails by one slot when AddPicture is called while the worker runs. }

 ComputeCellCount;                                                                                 { Recompute cells }
 AssignThumbsToCells;                                                                              { Show thumbnail }

 { Event }
 if Assigned(FThumbReady)
 then FThumbReady(Self);
end;




{--------------------------------------------------------------------------------------------------
   WORKER THREAD
--------------------------------------------------------------------------------------------------}

{ Receives notifications from worker thread each time a thumbnail is ready.
  The bitmap is retrieved from the thread's queue and assigned to the corresponding ThumbList entry.
  Note: Messages may arrive after thread termination - must check FBkgThread is still valid. }
procedure TCubicThumbs.WMThumbnailReady(VAR AMessage: TMessage);
VAR BMP: TBitmap;
    ACol, ARow: Integer;
begin
 { Guard against messages arriving after thread was freed }
 if NOT Assigned(FBkgThread) then EXIT;

 { During owner-form teardown, Destroy's WaitFor can pump this message while sibling controls
   (Progress) are already freed. Skip - the thread destructor frees the queued bitmaps. }
 if csDestroying in ComponentState then EXIT;

 BMP:= FBkgThread.PopPicture;
 if BMP = NIL then EXIT;                                                                            { Queue was empty - nothing to process }

 { Safety check: ensure ThreadProgress is within bounds }
 if (ThreadProgress < 0) OR (ThreadProgress >= ThumbList.Count) then
  begin
   FreeAndNil(BMP);
   EXIT;
  end;

 ThumbList.Phumbs[ThreadProgress]^.BMP:= BMP;

 { Refresh cell for this new thumbnail }
 ListIndex2Cells(ThreadProgress, ACol, ARow);
 InvalidateCell(ACol, ARow);

 { Increment progress }
 Inc(ThreadProgress);

 Progress.Hint:= IntToStr(Progress.Position+1) + ' of ' + IntToStr(Progress.Max);
 Progress.StepIt;
 Progress.Update;

 { Event: a new thumbnail was generated for an image by the worker thread }
 if Assigned(FThumbReady)
 then FThumbReady(Self);
end;






{--------------------------------------------------------------------------------------------------
   ASSIGN THUMBS
--------------------------------------------------------------------------------------------------}

{ Maps ThumbList entries to the grid's Objects array for display.
  Each cell stores a pointer to its corresponding ThumbPtr record.
  Empty cells at the end of the grid (when ThumbList.Count < total cells) are set to NIL. }
procedure TCubicThumbs.AssignThumbsToCells;
VAR
   Phumb: ThumbPtr;
   CurCell, ACol, ARow: Integer;
begin
 LightVcl.Common.System.CursorBusy;
 TRY
   for CurCell:= 0 to (RowCount* ColCount) -1 DO                                                    { For all grid cells }
    begin
     ListIndex2Cells(CurCell, ACol, ARow);                                                          { Translate scrollbar pos to grid cells }

     if CurCell< ThumbList.Count
     then
       begin
         { Assign record to grid's cell }
         Phumb:= ThumbList.Phumbs[CurCell];
         Objects[ACol, ARow]:= Pointer(Phumb);                                                        { Documentation: http://borland.newsgroups.archived.at/public.delphi.language.delphi.win32/200703/0703207671.html }
       end
     else
       Objects[ACol, ARow]:= NIL;                                                                   { I'm at the end of the grid. I don't have an image to assign to this cell }
    end;

 FINALLY
   CursorNotBusy;
 END;
end;







{--------------------------------------------------------------------------------------------------
   DRAW THUMBS
--------------------------------------------------------------------------------------------------}

{ Renders a single grid cell with its thumbnail image and filename caption.
  If thumbnail is not yet loaded, draws a diagonal stripe pattern as placeholder.
  The image is centered horizontally; the caption is drawn at the bottom of the cell. }
procedure TCubicThumbs.DrawCell(ACol, ARow: Longint; aRect: TRect; aState: TGridDrawState);
VAR
   X, Y, TextWidth, TextHeight: Integer;
   Phumb: ThumbPtr;
   BMP: TBitmap;
   FName: string;
   TmpRect: TRect;
begin
 inherited;
 if ThumbList.Count= 0 then EXIT;
 if (ACol>= ColCount) OR (ARow>= RowCount) then EXIT;                                              { This happens while the user resizes the form. The aCol parameter may be for example 10 but meantime the user shrinked the grid and now there are only 5 columns so aCol is invalid. }

 Phumb:= GetPhumb(ACol, ARow);
 if Phumb= NIL then EXIT;                                                                          { This is necessary when the program starts for the first time and the records are empty }

 { Compute text metrics }
 FName:= ExtractOnlyName(Phumb^.FileName);
 TextWidth := Canvas.TextWidth(FName);
 TextHeight:= Canvas.TextHeight('Tp');

 { Draw thumb }
 BMP:= Phumb^.BMP;
 if BMP= NIL
 then                                                                                              { Make sure I have a thumbnail }
  begin
   TmpRect.Top:= aRect.Top+ 6;
   TmpRect.Left:= aRect.Left+ 6;
   TmpRect.Right:= aRect.Right- 6;
   TmpRect.Bottom:= aRect.Bottom- 6;

   Canvas.Brush.Color := clRedDark;
   Canvas.Brush.Style := bsFDiagonal;
   SetBkColor(Canvas.Handle, clWhite);                                                             { Use this after Brush.Style!  }

   Canvas.FillRect(TmpRect);

   { Restore colors }
   Canvas.Brush.Color:= clWhite;
   Canvas.Brush.Style:= bsSolid;
  end
 else
  begin
   x:= aRect.Left+  (DefaultColWidth  - BMP.Width)  DIV 2;
   y:= aRect.Top + ((DefaultRowHeight - BMP.Height- TextHeight) DIV 2);
   Canvas.Draw(x, y, BMP);
  end;

 { Draw caption }
 if TextWidth< DefaultColWidth
 then X:= aRect.Left+ (DefaultColWidth - TextWidth) DIV 2
 else X:= aRect.Left+ 6;                                                                           { The text is longer than cell's width }
 aRect.Top:= aRect.Bottom - TextHeight -1;                                                         { Default text height is 13 }
 Canvas.TextRect(aRect, x, aRect.Top, FName);
end;








{--------------------------------------------------------------------------------------------------
   Metrics
--------------------------------------------------------------------------------------------------}
(* I GET NASTY 'A call to an OS function failed.' ERROR IF I UNCOMMENT THIS.
Probalby I access the property too early, during the creation of the control!
procedure TCubicThumbs.ComputeScrollBar;                                                           { Call it AFTER ComputeCellCount }
begin
   if NecessaryRows - RowCount> 0                                                                  { Note: scrollbar is indexed in 0.  RowCount represents the last (unscrollable) rows }
   then ScrollBars:= ssVertical
   else ScrollBars:= ssnone;
end; *)


procedure TCubicThumbs.ComputeCellCount;
begin
 ColCount:= Trunc (ClientWidth / (DefaultColWidth + 1));                                           { Thumbs per line. 1 is the width of the line that separates the cells }
 RowCount:= NecessaryRows;
end;


function TCubicThumbs.NecessaryRows: Integer;                                                      { Returns the number of rows necessary to display all thumbnails }
begin
 if ColCount= 0                                                                                    { Prevent 'Division by zero'. Happens when the grid is small small tiny }
 then Result:= 0
 else Result:= RoundUp(ThumbList.Count / ColCount);                                                { Number of rows necessary to display all images }
end;


procedure TCubicThumbs.SetCellSize;
begin
 if csCreating in ControlState then EXIT;

 DefaultColWidth := ThumbWidth + (CellSpacing* 2);
 DefaultRowHeight:= ThumbHeight+ (CellSpacing* 2) + Canvas.TextHeight('Tp');
end;








{--------------------------------------------------------------------------------------------------
   USER EVENT - SCROLLBAR CHANGED
--------------------------------------------------------------------------------------------------}
procedure TCubicThumbs.TopLeftChanged;
begin
 inherited;
 {TODO: Make it like this: generate thumbnails only for visible cells (and also few rows down as buffer). The thumb are generated only when the user scrolls down/up. Start a number of threads equal with the number of cores-1

  MaxThreads:= CPUCores-1;
  for i:= VisibleCells do
   if ThreadsBussy = MaxThreads                       all threads are bussy?
   then exit
   else
     for iThread:= 0 to MaxThreads do
       StartThread(FileName);


  When a thread ends the current job it asks the grid if it has more work to be done:

  Procedure OnThreadExit;
  begin
    if Grid.NeedsThumbs then StartThread(Grid.GetFile);
  end;
 }
end;


{--------------------------------------------------------------------------------------------------
   USER EVENT - FORM RESIZE
--------------------------------------------------------------------------------------------------}
procedure TCubicThumbs.Resize;                                                                     { http://stackoverflow.com/questions/14727765/how-do-i-respond-to-a-resize-event-in-my-custom-grid-control }
begin
 inherited Resize;
 if (csCreating in ControlState) OR (ThumbList= NIL) then EXIT;                                    { Design time / No image loaded }

 if ThumbList.Count> 0 then
  begin
   ComputeCellCount;
   AssignThumbsToCells;
  end;
end;


procedure TCubicThumbs.SetThumbWidth(CONST Width: integer);
begin
 ThumbWidth:= Width;
 SetCellSize;
 ComputeCellCount;

 if ThumbList.Count<> 0
 then AssignThumbsToCells;                                                                         { Update Grid }
end;


procedure TCubicThumbs.SetThumbHeight(CONST Height: integer);
begin
 ThumbHeight:= Height;
 SetCellSize;
 ComputeCellCount;

 if ThumbList.Count<> 0
 then AssignThumbsToCells;                                                                         { Update Grid }
end;


procedure TCubicThumbs.SetCellSpacing(CONST Value: integer);
begin
 CellSpacing:= Value;
 SetCellSize;
 ComputeCellCount;

 if ThumbList.Count<> 0
 then AssignThumbsToCells;                                                                         { Update Grid }
end;






{--------------------------------------------------------------------------------------------------
   ITEM INDEX
--------------------------------------------------------------------------------------------------}
function TCubicThumbs.getActiveItem: Integer;                                                      { Retuns the Index of the seleted thumb }
begin
 Result:= Cells2ListIndex(Col, Row);
end;

procedure TCubicThumbs.setActiveItem(CONST Index: Integer);
VAR myRect: TGridRect;
    ACol, ARow: Integer;
begin
 ListIndex2Cells(Index, ACol, ARow);

 myRect.Left  := ACol;
 myRect.Top   := ARow;
 myRect.Right := ACol;
 myRect.Bottom:= ARow;
 Selection := myRect;
end;



function TCubicThumbs.SelectedFile: string;
VAR Phumb: ThumbPtr;
begin
 Phumb:= GetSelectedPhumb;
 if Phumb<> NIL
 then Result:= Phumb^.FileName
 else Result:= '';
end;




{--------------------------------------------------------------------------------------------------
   INDEX 2 CELL CONVERSIONS
--------------------------------------------------------------------------------------------------}
function TCubicThumbs.Cells2ListIndex(CONST ACol, ARow: Integer): Integer;                         { to be verified }
begin
 Result:= (ARow * ColCount) + ACol;
end;


procedure TCubicThumbs.ListIndex2Cells(Index: Integer; OUT ACol, ARow: Integer);
begin
 if ColCount = 0 then                                                                              { Guard against division by zero when grid is very small }
  begin
   ACol:= 0;
   ARow:= 0;
   EXIT;
  end;
 ARow:= System.Trunc(Index / ColCount);
 ACol:= Index mod ColCount;
end;




{--------------------------------------------------------------------------------------------------
   THUMB ACCESS
--------------------------------------------------------------------------------------------------}

function TCubicThumbs.HasThumb(CONST Index: Integer): boolean;                                     { UNUSED }
begin
 Assert(Index>= 0);
 Assert(Index< ThumbList.Count);
 Result:= ThumbList.Phumbs[Index]^.BMP <> NIL;
end;


function TCubicThumbs.Thumb(CONST Index: Integer): TThumb;                                        { UNUSED }
begin
 Assert(Index>= 0);
 Assert(Index< ThumbList.Count);

 Result:= ThumbList.Phumbs[Index]^;
end;


{ Get phumb for specified cell. NIL if the cell shows no thumbnail.
  Reads ThumbList, not Objects[]: after Clear, or after the grid shrinks, Objects[] still holds the pointers of records that are already freed. }
function TCubicThumbs.GetPhumb(CONST ACol, ARow: Integer): ThumbPtr;
VAR Index: Integer;
begin
 Result:= NIL;
 if (ACol < 0) OR (ACol >= ColCount) OR (ARow < 0) then EXIT;

 Index:= Cells2ListIndex(ACol, ARow);                                                              { Same mapping as in AssignThumbsToCells }
 if Index < ThumbList.Count
 then Result:= ThumbList[Index];
end;


function TCubicThumbs.GetSelectedPhumb: ThumbPtr;                                                  { Get phumb for selected cell }
begin
 Result:= GetPhumb(Selection.Left, Selection.Top);
end;











function TCubicThumbs.Statistics: string;
begin
 Result:=
   'Necessary rows: ' + IntToStr(NecessaryRows)                         + CRLFw+                         { Number of rows necessary to display all images }
   'ColCount: '       + IntToStr(ColCount)                              + CRLFw+
   'RowCount: '       + IntToStr(RowCount)                              + CRLFw+
   'Current RAM: '    + FormatBytes(ThumbList.GetTotalRamSize, 2)    + CRLFw+
   'ThumbWidth: '     + IntToStr(ThumbWidth)      + CRLFw+
   'ThumbHeight: '    + IntToStr(ThumbHeight)     + CRLFw+
   'CellSpacing: '    + IntToStr(CellSpacing)     + CRLFw+
   'TextHeight: '     + IntToStr(Canvas.TextHeight('Tp'))      + CRLFw;
end;


procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TCubicThumbs]);
end;















{--------------------------------------------------------------------------------------------------
   TThumbList CREATE
--------------------------------------------------------------------------------------------------}
destructor TThumbList.Destroy;
begin
 Clear;                                                                                            { clear the list to dispose of any pointers still stored first }
 inherited Destroy;
end;


procedure TThumbList.Clear;
VAR
   i: Integer;
   Phumb: ThumbPtr;
begin
 for i:= 0 to Pred(Count) DO                                                                       { dispose of the memory pointed to by all pointers in the list that are not Nil }
  begin
   Phumb:= Phumbs[i];
   Assert(Phumb <> NIL);
   FreeAndNil(Phumb^.BMP);
   Dispose(Phumb);
  end;

 inherited Clear;                                                                                  { call the Clear method inherited from TList to set Count to 0 }
end;




{--------------------------------------------------------------------------------------------------
   ITEM ACCESS
--------------------------------------------------------------------------------------------------}
function TThumbList.GetRecord(Index: Integer): ThumbPtr;
begin
 Result:= ThumbPtr(Items[index]);                                                                  { return the pointer in slot index, typecast to PRecord }
end;


procedure TThumbList.SetRecord(Index: Integer; Pointer: ThumbPtr);                                 { http://users.atw.hu/delphicikk/listaz.php?id=2207&oldal=1 }
VAR aThumb: ThumbPtr;
begin
 aThumb:= Phumbs[index];                                                                            { get the pointer currently in slot index }
 if aThumb <> Pointer then
  begin
    if aThumb <> NIL then
     begin
      FreeAndNil(aThumb^.BMP);                                                                      { Dispose only finalizes managed fields (the string); the bitmap must be freed explicitly or it leaks }
      Dispose(aThumb);                                                                              { if it is different from the one we are asked to put into this slot, check if it is <> Nil. If so, dispose of the memory it points at! }
     end;
    Items[index] := Pointer;                                                                       { store the passed pointer into the slot }
  end;
end;


procedure TThumbList.ReleaseBitmap(const Index: Integer);                                          { UNUSED } { Release the cache at specified position }
begin
 FreeAndNil(Phumbs[Index]^.BMP);
end;




{--------------------------------------------------------------------------------------------------
   RAM INFO
--------------------------------------------------------------------------------------------------}
function TThumbList.GetRamSize(Phumb: ThumbPtr): Int64;                                            { Returns memory requirements for specified record }
begin
 { Add record size }
 Result:= SizeOf(TThumb);                                                                          { SizeOf returns the storage size, in bytes, of either a Variable or Type. }

 { Add strings for filenames }
 Result:= Result+ GetStringRAMSize(Phumb^.FileName);

 { Add bitmaps }
 if Phumb^.BMP<> NIL
 then Result:= Result+ GetBitmapRamSize(Phumb^.BMP);
end;


function TThumbList.GetTotalRamSize: Int64;                                                        { Returns memory requirements. May be a bit slow since it iterates all images. }
VAR Phumb: ThumbPtr;
begin
 Result:= 0;
 for Phumb in Self
  DO Result:= Result+ GetRamSize(Phumb);
end;





end.{----------------------------------------------------------------------------------------------







procedure TCubicThumbs.GenerateThumbs(CONST StartFrom: Integer);                                   { Generates an entire row of thumbnails, starting from position ListIndex }
VAR Index, EndAt: Integer;
begin
 EndAt:= StartFrom + ColCount;
 if EndAt >= ThumbList.Count
 then EndAt:= ThumbList.Count-1;

 for Index:= StartFrom to EndAt DO
   if NOT HasThumb(Index)
   then ThumbList.Phumbs[Index]^.BMP:= GenerateThumbnail(Thumb(Index).FileName, ThumbWidth, ThumbHeight);
end;


