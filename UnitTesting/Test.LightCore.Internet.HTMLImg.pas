unit Test.LightCore.Internet.HTMLImg;

{=============================================================================================================
   Unit tests for LightCore.Internet.HTMLImg - the paths of the <img> tags.
   No test touches the disk or the Internet: the routines work on text only.
   The full paths are Windows paths, so the fixture is for Windows.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  LightCore.Internet.HTMLImg;

type
  [TestFixture]
  TTestHtmlImg = class
  private
    procedure CheckRelative(CONST Expected, HtmlLine: string; CONST Msg: string);
  public
    { One image }
    [Test] procedure Relative_PathInsideFolder;
    [Test] procedure Relative_WebAddressStays;
    [Test] procedure Relative_RelativePathStays;
    [Test] procedure Relative_NoUsableSrcStays;

    { More images on one line }
    [Test] procedure Relative_EveryImageOfTheLine;
    [Test] procedure Relative_ImageAfterABadTag;
    [Test] procedure Relative_WholeBody;

    { A path outside the folder }
    [Test] procedure Relative_PathOutsideFolderStays;
    [Test] procedure Relative_SimilarFolderNameIsOutside;
    [Test] procedure Relative_DotDotInsidePath;

    { Special characters }
    [Test] procedure Relative_BrokenPercentEscape;
    [Test] procedure Relative_PlusSignStays;
    [Test] procedure Relative_AmpersandInFolderName;

    { The other direction }
    [Test] procedure Full_EveryImageOfTheLine;
    [Test] procedure Full_WebAddressAndBrokenEscape;
  end;

implementation

CONST
  Folder = 'C:\My site\';


procedure TTestHtmlImg.CheckRelative(CONST Expected, HtmlLine: string; CONST Msg: string);
begin
  Assert.AreEqual(Expected, MakeImgRelativePath(HtmlLine, Folder), FALSE, Msg);
end;


procedure TTestHtmlImg.Relative_PathInsideFolder;
begin
  CheckRelative('<p><IMG alt="x" src="resources/my%20cat.png">text</p>', '<p><IMG alt="x" src="C:\My site\resources\my cat.png">text</p>'            , 'A Windows path');
  CheckRelative('<img src="resources/my%20cat.png">'                   , '<img src="file:///C:/My%20site/resources/my%20cat.png">'                    , 'A file:/// address');
  CheckRelative('<img src="resources/cat.png">'                        , '<img src="c:/MY SITE/resources/cat.png">'                                  , 'Windows ignores the letter case of a folder');
  CheckRelative('<img src=''cat.png'' width="5">'                      , '<img src=''C:\My site\cat.png'' width="5">'                                , 'Single quotes');
  CheckRelative('<img src="cat.png">'                                  , '<img src=C:\My%20site\cat.png>'                                            , 'No quotes');
end;


procedure TTestHtmlImg.Relative_WebAddressStays;
begin
  CheckRelative('<img src="http://example.com/a.png">'             , '<img src="http://example.com/a.png">'             , 'http');
  CheckRelative('<img src="https://example.com/a.png?w=5&amp;h=6">', '<img src="https://example.com/a.png?w=5&amp;h=6">', 'https with a query');
  CheckRelative('<img src="https://example.com/my%20cat.png">'     , '<img src="https://example.com/my cat.png">'       , 'A space is written as %20');
  CheckRelative('<img src="//cdn.example.com/a.png">'              , '<img src="//cdn.example.com/a.png">'              , 'An address without a scheme');
  CheckRelative('<img src="data:image/png;base64,iVBORw0KGgo/AA==">', '<img src="data:image/png;base64,iVBORw0KGgo/AA==">', 'An image inside the page');
end;


procedure TTestHtmlImg.Relative_RelativePathStays;
begin
  CheckRelative('<img src="resources/my%20cat.png">', '<img src="resources/my%20cat.png">', 'An escape is not escaped again');
  CheckRelative('<img src="resources/my%20cat.png">', '<img src="resources\my cat.png">'  , 'A backslash becomes a slash, a space %20');
  CheckRelative('<img src="../other/a%20b.png">'    , '<img src="../other/a b.png">'      , 'A path the user wrote with ..');
  CheckRelative('<img src="/img/cat.png">'          , '<img src="/img/cat.png">'          , 'A path from the root of the website');
end;


procedure TTestHtmlImg.Relative_NoUsableSrcStays;
begin
  CheckRelative(''                                 , ''                                 , 'An empty line');
  CheckRelative('<p>No image, C:\My site\a.png</p>', '<p>No image, C:\My site\a.png</p>', 'No img tag');
  CheckRelative('<img alt="no src">'               , '<img alt="no src">'               , 'No src');
  CheckRelative('<img src="">'                     , '<img src="">'                     , 'An empty src');
  CheckRelative('text <img src="C:\My site\a.png"' , 'text <img src="C:\My site\a.png"' , 'A tag with no end');
end;


procedure TTestHtmlImg.Relative_EveryImageOfTheLine;
begin
  CheckRelative('<img src="a.png"><img src="b.png">',
                '<img src="C:\My site\a.png"><img src="C:\My site\b.png">', 'Two images');
  CheckRelative('<p>1 <img src="resources/a.png"> 2 <IMG src="https://example.com/b.png"> 3 <img src="resources/c%20d.png"> 4</p>',
                '<p>1 <img src="C:\My site\resources\a.png"> 2 <IMG src="https://example.com/b.png"> 3 <img src="file:///C:/My%20site/resources/c%20d.png"> 4</p>', 'Three images with text between them');
end;


procedure TTestHtmlImg.Relative_ImageAfterABadTag;
begin
  CheckRelative('<img alt="no src"><img src="b.png">', '<img alt="no src"><img src="C:\My site\b.png">', 'An image after a tag with no src');
  CheckRelative('<img src="D:\x.png"><img src="b.png">', '<img src="D:\x.png"><img src="C:\My site\b.png">', 'An image after one that stays as it is');
end;


procedure TTestHtmlImg.Relative_WholeBody;
begin
  Assert.AreEqual('<p>one</p>'#13#10'<img src="a.png"> <img src="b.png">'#13#10'<img src="c.png">'#13#10,
    MakeImgRelativePaths('<p>one</p>'#13#10'<img src="C:\My site\a.png"> <img src="C:\My site\b.png">'#13#10'<img src="C:\My site\c.png">', Folder), FALSE);
  Assert.AreEqual('', MakeImgRelativePaths('', Folder), FALSE, 'An empty body');
end;


{ A path that leads out of the folder has no relative form that works on a web server, so the caller must still see the full path }
procedure TTestHtmlImg.Relative_PathOutsideFolderStays;
begin
  CheckRelative('<img src="C:\Pictures\my cat.png">'            , '<img src="C:\Pictures\my cat.png">'            , 'The same drive');
  CheckRelative('<img src="Q:\Pictures\cat.png">'               , '<img src="Q:\Pictures\cat.png">'               , 'Another drive');
  CheckRelative('<img src="file:///C:/Pictures/my%20cat.png">'  , '<img src="file:///C:/Pictures/my%20cat.png">'  , 'A file:/// address');
  CheckRelative('<img src="\\server\share\cat.png">'            , '<img src="\\server\share\cat.png">'            , 'A network path');
end;


procedure TTestHtmlImg.Relative_SimilarFolderNameIsOutside;
begin
  CheckRelative('<img src="C:\My site 2\cat.png">', '<img src="C:\My site 2\cat.png">', 'A folder whose name starts with the name of the site folder');
end;


procedure TTestHtmlImg.Relative_DotDotInsidePath;
begin
  CheckRelative('<img src="C:\My site\..\Private\cat.png">', '<img src="C:\My site\..\Private\cat.png">', 'The .. leads out of the folder');
  CheckRelative('<img src="img/cat.png">'                  , '<img src="C:\My site\old\..\img\cat.png">' , 'The .. stays in the folder');
end;


{ '%of' is no escape (RFC 3986, section 2.1: '%' and two hexadecimal digits) }
procedure TTestHtmlImg.Relative_BrokenPercentEscape;
begin
  CheckRelative('<img src="resources/50%25off.png">'          , '<img src="C:\My site\resources\50%off.png">'         , 'A file name that holds a percent sign');
  CheckRelative('<img src="resources/50%25off.png">'          , '<img src="resources/50%off.png">'                    , 'A relative path');
  CheckRelative('<img src="https://example.com/50%25off.png">', '<img src="https://example.com/50%off.png">'          , 'A web address');
  CheckRelative('<img src="https://example.com/caf%E9.png">'  , '<img src="https://example.com/caf%E9.png">'          , 'An escape that is not UTF-8');
  CheckRelative('<img src="caf%25E9.png">'                    , '<img src="C:\My site\caf%E9.png">'                    , 'A full path whose file name looks like an escape that is not UTF-8');
  CheckRelative('<img src="data:image/svg+xml;utf8,a b">'     , '<img src="data:image/svg+xml;utf8,a b">'             , 'The text of a data: picture is not touched');
end;


{ A '+' is a space only in the query of an address, never in a path }
procedure TTestHtmlImg.Relative_PlusSignStays;
begin
  CheckRelative('<img src="a+b.png">'                       , '<img src="C:\My site\a+b.png">'              , 'A file name');
  CheckRelative('<img src="resources/a+b.png">'             , '<img src="resources/a+b.png">'               , 'A relative path');
  CheckRelative('<img src="https://example.com/a+b.png">'   , '<img src="https://example.com/a+b.png">'     , 'A web address');
  CheckRelative('<img src="data:image/png;base64,iVBOR+w0">', '<img src="data:image/png;base64,iVBOR+w0">'  , 'An image inside the page: the + is part of the base64 text');
end;


procedure TTestHtmlImg.Relative_AmpersandInFolderName;
begin
  Assert.AreEqual('<img src="a&amp;b.png">', MakeImgRelativePath('<img src="C:\Tom &amp; Ann\a&amp;b.png">', 'C:\Tom & Ann\'), FALSE);
end;


procedure TTestHtmlImg.Full_EveryImageOfTheLine;
begin
  Assert.AreEqual('<img src="file:///C:/My%20site/a.png"> <img src="file:///C:/My%20site/img/b.png">',
    MakeImgFullPath('<img src="a.png"> <img src="img/b.png">', Folder), FALSE);
  Assert.AreEqual('<img src="file:///C:/My%20site/a.png">'#13#10, ExpandRelativePaths('<img src="a.png">', Folder), FALSE, 'A whole body');
end;


procedure TTestHtmlImg.Full_WebAddressAndBrokenEscape;
begin
  Assert.AreEqual('<img src="https://example.com/a.png">', MakeImgFullPath('<img src="https://example.com/a.png">', Folder), FALSE, 'A web address has no folder on this PC');
  Assert.AreEqual('<img src="file:///C:/My%20site/50%25off.png">', MakeImgFullPath('<img src="50%off.png">', Folder), FALSE, 'A file name that holds a percent sign');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestHtmlImg);

end.
