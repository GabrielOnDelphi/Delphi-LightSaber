unit Test.LightVcl.Visual.ThumbViewerM;

{=============================================================================================================
   Unit tests for LightVcl.Visual.ThumbViewerM.pas (TCubicThumbs)
   AddPicture is synchronous. LoadFolder uses the worker thread, which Test.LightVcl.Graph.Loader.Thread covers;
   here only the way from the worker to the right record of the list is tested.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  Winapi.Windows,
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils,
  System.Classes,
  Vcl.Forms,
  Vcl.Graphics,
  LightVcl.Visual.ThumbViewerM;

type
  [TestFixture]
  TTestCubicThumbs = class
  private
    FTempDir: string;
    FForm: TForm;
    FThumbs: TCubicThumbs;
    function CreateBmpFile(CONST Name: string; W, H: Integer; PixelFormat: TPixelFormat): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestAddPicture_StaysInsideBox;

    [Test]
    procedure TestAddPicture_Panorama_StaysInsideBox;

    [Test]
    procedure TestAddPicture_InvalidThumbSize_Raises;

    [Test]
    procedure TestClear_SelectedFileIsEmpty;

    [Test]
    procedure TestCreate_TwoViewersWithTheSameOwner;

    [Test]
    procedure TestLoadFolder_BrokenPicture_TheNextOnesKeepTheirNames;
  end;

implementation

uses
  Vcl.ComCtrls,
  LightCore.IO,
  LightVcl.Graph.Loader.Thread,
  Test.RunFolder;

CONST
  RunPrefix = 'TestVclCubicThumbs';


procedure TTestCubicThumbs.Setup;
begin
  FTempDir:= NewRunFolder(RunPrefix);

  { CreateNew: a form class declared in code has no DFM resource. The form is never shown. }
  FForm:= TForm.CreateNew(NIL);
  FForm.Width := 800;
  FForm.Height:= 600;

  FThumbs:= TCubicThumbs.Create(FForm);
  FThumbs.Parent:= FForm;
  FThumbs.Width := 700;
  FThumbs.Height:= 500;
  FThumbs.ThumbWidth := 100;
  FThumbs.ThumbHeight:= 100;
end;


procedure TTestCubicThumbs.TearDown;
begin
  FreeAndNil(FThumbs);
  FreeAndNil(FForm);
  DeleteRunFolder(FTempDir, RunPrefix);
  FTempDir:= '';
end;


function TTestCubicThumbs.CreateBmpFile(CONST Name: string; W, H: Integer; PixelFormat: TPixelFormat): string;
var
  Bmp: TBitmap;
begin
  Result:= TPath.Combine(FTempDir, Name);
  Bmp:= TBitmap.Create;
  TRY
    Bmp.PixelFormat:= PixelFormat;
    Bmp.SetSize(W, H);
    Bmp.SaveToFile(Result);
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


{ 400x300 into a 100x100 box must come out 100x75.
  The auto-detect resize mode returns 110x83 here, and TCubicThumbs.DrawCell then paints the thumbnail over the neighbouring cell. }
procedure TTestCubicThumbs.TestAddPicture_StaysInsideBox;
var
  BMP: TBitmap;
begin
  FThumbs.AddPicture(CreateBmpFile('img400x300.bmp', 400, 300, pf24bit));

  Assert.AreEqual(1, FThumbs.ThumbList.Count, 'One thumbnail expected');
  BMP:= FThumbs.ThumbList[0]^.BMP;
  Assert.IsNotNull(BMP, 'Thumbnail should have been generated');
  Assert.AreEqual(100, BMP.Width,  'Thumbnail width');
  Assert.AreEqual(75,  BMP.Height, 'Thumbnail height');
end;


{ 7000x1000 is panoramic for LightCore.Math.IsPanoramic. RResizeParams leaves it at full size unless ResizePanoram is TRUE. }
procedure TTestCubicThumbs.TestAddPicture_Panorama_StaysInsideBox;
var
  BMP: TBitmap;
begin
  FThumbs.AddPicture(CreateBmpFile('panorama.bmp', 7000, 1000, pf1bit));

  BMP:= FThumbs.ThumbList[0]^.BMP;
  Assert.IsNotNull(BMP, 'Thumbnail should have been generated');
  Assert.AreEqual(100, BMP.Width, 'Panorama thumbnail must be fitted to the box width');
  Assert.IsTrue(BMP.Height <= 100, 'Panorama thumbnail height should be <= 100 but is ' + IntToStr(BMP.Height));
end;


procedure TTestCubicThumbs.TestAddPicture_InvalidThumbSize_Raises;
begin
  FThumbs.ThumbWidth:= 0;
  Assert.WillRaise(
    procedure
    begin
      FThumbs.AddPicture(TPath.Combine(FTempDir, 'any.bmp'));
    end,
    Exception,
    'AddPicture must raise when ThumbWidth is 0');
  Assert.AreEqual(0, FThumbs.ThumbList.Count, 'Nothing may be added when the size is invalid');
end;


{ Clear frees the records. The selected cell must not lead to a freed record. }
procedure TTestCubicThumbs.TestClear_SelectedFileIsEmpty;
var
  FileName: string;
begin
  FileName:= CreateBmpFile('selected.bmp', 40, 30, pf24bit);
  FThumbs.AddPicture(FileName);
  Assert.AreEqual(FileName, FThumbs.SelectedFile, 'Precondition: the first cell is selected');

  FThumbs.Clear;

  Assert.IsTrue(FThumbs.GetSelectedPhumb = NIL, 'The selected cell still leads to a freed record');
  Assert.AreEqual('', FThumbs.SelectedFile);
end;


{ TComponent.ValidateRename raises EComponentError when two components of one owner get the same name }
procedure TTestCubicThumbs.TestCreate_TwoViewersWithTheSameOwner;
var
  Second: TCubicThumbs;
begin
  Second:= TCubicThumbs.Create(FForm);
  TRY
    Assert.AreEqual('', Second.Name, 'A viewer made in code gives itself no name');
  FINALLY
    FreeAndNil(Second);
  END;
end;


{ Three pictures, the second one is broken. Each good picture has its own shape, so a thumbnail tells from which file it comes:
  1.bmp 400x200 gives 100x50, 3.bmp 200x400 gives 50x100 }
procedure TTestCubicThumbs.TestLoadFolder_BrokenPicture_TheNextOnesKeepTheirNames;
var
  Msg: TMsg;
  Deadline: UInt64;
  Broken: TStringStream;
  i, Ready: Integer;
  Found: string;
  BMP: TBitmap;
begin
  CreateBmpFile('1.bmp', 400, 200, pf24bit);
  CreateBmpFile('3.bmp', 200, 400, pf24bit);
  Broken:= TStringStream.Create('This is not a picture');
  TRY
    Broken.SaveToFile(TPath.Combine(FTempDir, '2.bmp'));
  FINALLY
    FreeAndNil(Broken);
  END;

  FThumbs.Progress:= TProgressBar.Create(FForm);
  FThumbs.Progress.Parent:= FForm;
  FThumbs.LoadFolder(FTempDir);
  Assert.AreEqual(3, FThumbs.ThumbList.Count, 'Precondition: three files');

  { Hand the messages of the worker thread to the viewer until both thumbnails arrived }
  Deadline:= GetTickCount64 + 10000;
  REPEAT
    CheckSynchronize(5);              { The worker logs the broken file through Synchronize }
    while PeekMessage(Msg, FThumbs.Handle, WM_THUMBNAIL_NOTIFY, WM_THUMBNAIL_NOTIFY, PM_REMOVE) DO
      DispatchMessage(Msg);

    Ready:= 0;
    for i:= 0 to FThumbs.ThumbList.Count-1 DO
      if FThumbs.ThumbList[i]^.BMP <> NIL
      then Inc(Ready);
  UNTIL (Ready = 2) OR (GetTickCount64 > Deadline);

  { One string, so a failure shows all three files }
  Found:= '';
  for i:= 0 to FThumbs.ThumbList.Count-1 DO
   begin
    BMP:= FThumbs.ThumbList[i]^.BMP;
    Found:= Found + ExtractFileName(FThumbs.ThumbList[i]^.FileName) + '=';
    if BMP = NIL
    then Found:= Found + 'none '
    else Found:= Found + IntToStr(BMP.Width) + 'x' + IntToStr(BMP.Height) + ' ';
   end;
  Assert.AreEqual('1.bmp=100x50 2.bmp=none 3.bmp=50x100 ', Found);
  Assert.AreEqual(3, FThumbs.Progress.Position, 'The progress bar counts the broken file too');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestCubicThumbs);

end.
