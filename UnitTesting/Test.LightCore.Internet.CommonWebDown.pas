unit Test.LightCore.Internet.CommonWebDown;

{=============================================================================================================
   Unit tests for LightCore.Internet.CommonWebDown.pas
   Tests the Unsplash image extraction functionality.

   These tests need no internet.
   DownloadUnsplashPage_DeadUrl_LogsWithoutPopUp connects to port 1 of this PC, where nothing listens.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  LightCore.IO,
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils;

type
  [TestFixture]
  TTestCommonWebDown = class
  private
    FTempDir: string;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Parameter Validation Tests }
    [Test]
    procedure TestGetUnsplashImage_EmptyURL;

    [Test]
    procedure TestGetUnsplashImage_EmptyLocalFile;

    [Test]
    procedure TestGetUnsplashImage_BothEmpty;

    { Invalid URL Tests }
    [Test]
    procedure TestGetUnsplashImage_InvalidURL_ReturnsFalse;

    [Test]
    procedure TestGetUnsplashImage_NonUnsplashURL_ReturnsFalse;

    { The page and its og:image tag. The tags of the ExtractUnsplashImageUrl tests are written by hand }
    [Test]
    procedure ExtractUnsplashImageUrl_UrlWithQuery_DropsQuery;
    [Test]
    procedure ExtractUnsplashImageUrl_UrlWithoutQuery_KeepsUrl;
    [Test]
    procedure ExtractUnsplashImageUrl_NoOgImageTag_ReturnsEmpty;
    [Test]
    procedure ExtractUnsplashImageUrl_NoReactHelmetAttribute_FindsUrl;
    [Test]
    procedure ExtractUnsplashImageUrl_OgImageAltTagFirst_FindsImageUrl;
    [Test]
    procedure DownloadUnsplashPage_DeadUrl_LogsWithoutPopUp;
  end;

implementation

uses
  LightCore.Download,
  LightCore.Internet.CommonWebDown,
  LightCore.AppData,
  LightCore.LogRam,
  LightCore.LogTypes,
  Test.LightCore.Download,
  Test.RunFolder;

CONST
  RunPrefix = 'TestLcCommonWebDown';


TYPE
  { Counts the pop-up requests of AppDataCore.RamLog. Registered last, so it is the newest observer: the one PopUpWindow calls, and no real log window opens }
  TWebDownPopUpCounter = class(TInterfacedObject, ILogObserver)
  public
    PopUps: Integer;
    procedure Populate;
    procedure PopUpWindow;
  end;

procedure TWebDownPopUpCounter.Populate;
begin
end;

procedure TWebDownPopUpCounter.PopUpWindow;
begin
  Inc(PopUps);
end;


{ How many request heads TLocalHttpServer.Requests holds: each one starts with its request line 'GET /' }
function CountRequests(CONST Requests: string): Integer;
VAR P: Integer;
begin
  Result:= 0;
  P:= Pos('GET /', Requests);
  while P > 0 do
    begin
      Inc(Result);
      P:= Pos('GET /', Requests, P + 1);
    end;
end;


procedure TTestCommonWebDown.Setup;
begin
  FTempDir:= NewRunFolder(RunPrefix);
end;


procedure TTestCommonWebDown.TearDown;
begin
  DeleteRunFolder(FTempDir, RunPrefix);
  FTempDir:= '';
end;


{ Parameter Validation Tests }

procedure TTestCommonWebDown.TestGetUnsplashImage_EmptyURL;
begin
  Assert.WillRaise(
    procedure
    begin
      GetUnsplashImage('', TPath.Combine(FTempDir, 'test.jpg'));
    end,
    EAssertionFailed,
    'Should raise assertion for empty URL');
end;


procedure TTestCommonWebDown.TestGetUnsplashImage_EmptyLocalFile;
begin
  Assert.WillRaise(
    procedure
    begin
      GetUnsplashImage('https://unsplash.com/photos/test', '');
    end,
    EAssertionFailed,
    'Should raise assertion for empty LocalFile');
end;


procedure TTestCommonWebDown.TestGetUnsplashImage_BothEmpty;
begin
  Assert.WillRaise(
    procedure
    begin
      GetUnsplashImage('', '');
    end,
    EAssertionFailed,
    'Should raise assertion when both parameters are empty');
end;


{ Invalid URL Tests }

procedure TTestCommonWebDown.TestGetUnsplashImage_InvalidURL_ReturnsFalse;
var
  Result: Boolean;
begin
  // This test requires network access but will fail gracefully
  // An invalid/unreachable URL should return False without crashing
  Result:= GetUnsplashImage('https://invalid-domain-that-does-not-exist-12345.com/photo',
                            TPath.Combine(FTempDir, 'test.jpg'));

  Assert.IsFalse(Result, 'Should return False for invalid/unreachable URL');
end;


{ A non-Unsplash page, served by TLocalHttpServer on 127.0.0.1: it downloads fine but has no og:image meta tag.
  GetUnsplashImage must stop at the missing tag: return FALSE, write no file and request nothing more. }
procedure TTestCommonWebDown.TestGetUnsplashImage_NonUnsplashURL_ReturnsFalse;
CONST
  PAGE_WITHOUT_IMAGE = '<html><head><meta property="og:title" content="Not an Unsplash page"></head><body>No image</body></html>';
var
  Server: TLocalHttpServer;
  LocalFile, Page, Requests: string;
  Found: Boolean;
begin
  LocalFile:= TPath.Combine(FTempDir, 'test.jpg');
  Server:= TLocalHttpServer.Create(PAGE_WITHOUT_IMAGE);
  try
    { The page must arrive, or GetUnsplashImage would leave through its "empty page" exit instead of the "no tag" exit }
    Page:= DownloadAsString(Server.Url('/precheck'));
    Found:= GetUnsplashImage(Server.Url('/photos/no-image'), LocalFile);
    Server.Stop;
    Requests:= Server.Requests;
  finally
    FreeAndNil(Server);
  end;

  Assert.AreEqual(PAGE_WITHOUT_IMAGE, Page, 'The local server must deliver the page');
  Assert.IsFalse(Found, 'A page without the og:image meta tag must give FALSE');
  Assert.IsFalse(FileExists(LocalFile), 'No file may be written');
  Assert.IsTrue(Pos('GET /photos/no-image HTTP/1.1', Requests) > 0, 'GetUnsplashImage must request the given URL. Requests: ' + Requests);
  Assert.AreEqual(2, CountRequests(Requests), 'The precheck and the page, and no image download. Requests: ' + Requests);
end;


{ The tag shape GetUnsplashImage was written for: the React attribute, then property, then content }
procedure TTestCommonWebDown.ExtractUnsplashImageUrl_UrlWithQuery_DropsQuery;
CONST
  Html = '<html><head>' +
         '<meta data-react-helmet="true" property="og:image" content="https://images.unsplash.com/photo-123456?ixlib=rb-1.2.1&w=1200">' +
         '</head></html>';
begin
  Assert.AreEqual('https://images.unsplash.com/photo-123456', ExtractUnsplashImageUrl(Html), 'The query string must be cut off');
end;


procedure TTestCommonWebDown.ExtractUnsplashImageUrl_UrlWithoutQuery_KeepsUrl;
CONST
  Html = '<html><head>' +
         '<meta data-react-helmet="true" property="og:image" content="https://images.unsplash.com/photo-123456">' +
         '</head></html>';
begin
  Assert.AreEqual('https://images.unsplash.com/photo-123456', ExtractUnsplashImageUrl(Html), 'A URL with no "?" has no query string to cut: it must come back whole');
end;


procedure TTestCommonWebDown.ExtractUnsplashImageUrl_NoOgImageTag_ReturnsEmpty;
CONST
  Html = '<html><head><title>No Image Here</title>' +
         '<meta property="og:title" content="https://images.unsplash.com/not-an-image">' +
         '</head></html>';
begin
  Assert.AreEqual('', ExtractUnsplashImageUrl(Html), 'A page with no og:image tag has no image URL');
end;


{ The plain Open Graph form, with no data-react-helmet attribute }
procedure TTestCommonWebDown.ExtractUnsplashImageUrl_NoReactHelmetAttribute_FindsUrl;
CONST
  Html = '<html><head>' +
         '<meta property="og:image" content="https://images.unsplash.com/photo-123456?ixid=abc&w=1200"/>' +
         '</head></html>';
begin
  Assert.AreEqual('https://images.unsplash.com/photo-123456', ExtractUnsplashImageUrl(Html), 'The og:image tag must be found without the data-react-helmet attribute');
end;


{ "og:image:alt" starts with the same letters as "og:image". The alt text must not be taken for the image URL. }
procedure TTestCommonWebDown.ExtractUnsplashImageUrl_OgImageAltTagFirst_FindsImageUrl;
CONST
  Html = '<html><head>' +
         '<meta data-react-helmet="true" property="og:image:alt" content="A car on a forest road">' +
         '<meta data-react-helmet="true" property="og:image" content="https://images.unsplash.com/photo-123456?w=1200">' +
         '</head></html>';
begin
  Assert.AreEqual('https://images.unsplash.com/photo-123456', ExtractUnsplashImageUrl(Html), 'The URL must come from the og:image tag, not from the og:image:alt tag');
end;


{ T410: a page download that fails is a fault of the website (or of the connection), not of the program.
  The failure logs one warning, and the log window does not pop up although ShowLogOnError is TRUE. }
procedure TTestCommonWebDown.DownloadUnsplashPage_DeadUrl_LogsWithoutPopUp;
CONST
  DeadUrl = 'http://127.0.0.1:1/';   { Port 1 of this PC: nothing listens there, so the connection fails without the internet }
VAR
  Html, ErrorMsg: string;
  Counter: TWebDownPopUpCounter;
  CounterRef: ILogObserver;
  OldShow: Boolean;
  WarnsBefore: Integer;
begin
  Assert.IsNotNull(AppDataCore, 'Precondition: the runner created AppDataCore');
  Assert.IsNotNull(AppDataCore.RamLog, 'Precondition: AppDataCore has its log');

  Counter:= TWebDownPopUpCounter.Create;
  CounterRef:= Counter;
  OldShow:= AppDataCore.ShowLogOnError;
  AppDataCore.RamLog.RegisterLogObserver(CounterRef);
  TRY
    AppDataCore.ShowLogOnError:= TRUE;
    WarnsBefore:= AppDataCore.RamLog.Count(TRUE, lvWarnings);   { Warnings and errors }

    Html:= DownloadUnsplashPage(DeadUrl, ErrorMsg);

    Assert.AreEqual('', Html, 'Precondition: nothing can be downloaded from '+ DeadUrl);
    Assert.IsTrue(ErrorMsg <> '', 'Precondition: the failed download must say why');
    Assert.AreEqual(WarnsBefore+ 1, AppDataCore.RamLog.Count(TRUE, lvWarnings), 'The failed download must log one warning');
    Assert.AreEqual(0, Counter.PopUps, 'A failed page download must not pop up the log window');
  FINALLY
    AppDataCore.RamLog.UnregisterLogObserver(CounterRef);
    AppDataCore.ShowLogOnError:= OldShow;
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestCommonWebDown);

end.
