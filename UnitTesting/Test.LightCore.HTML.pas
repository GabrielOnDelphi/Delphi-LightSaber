unit Test.LightCore.HTML;

{=============================================================================================================
   2026.01.30
   Unit tests for LightCore.HTML
   Tests HTML parsing, tag extraction, URL manipulation

   Requires: TESTINSIGHT compiler directive for TestInsight integration
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes;

type
  [TestFixture]
  TTestLightCoreHTML = class
  public
    { Body Extraction Tests }
    [Test]
    procedure TestGetBodyFromHtml;

    [Test]
    procedure TestGetBodyFromHtml_Empty;

    [Test]
    procedure TestGetBodyFromHtml_WithAttributes;            { Regression: <body class="..."> must still parse. }

    [Test]
    procedure TestGetBodyFromHtml_Missing;                   { Regression: missing <body> tag must return '' instead of garbage. }

    [Test]
    procedure TestGetBodyFromHtml_UppercaseTags;             { Regression: </BODY> must match (was case-sensitive on close tag). }

    { Tag Stripping Tests }
    [Test]
    procedure TestStripAllTags;

    [Test]
    procedure TestStripAllTags_NoTags;

    [Test]
    procedure TestStripAllTags_NestedTags;

    { Line Extraction Tests }
    [Test]
    procedure TestExtractLine;

    { Quote Position Tests }
    [Test]
    procedure TestFindQuoteStart_DoubleQuotes;

    [Test]
    procedure TestFindQuoteStart_SingleQuotes;

    [Test]
    procedure TestFindQuoteEnd;

    { Attribute Extraction Tests }
    [Test]
    procedure TestExtractAttribValue_Href;

    [Test]
    procedure TestExtractAttribValue_Src;

    [Test]
    procedure TestExtractAttribValue_SingleQuotes;

    [Test]
    procedure TestExtractAttribValue_NotFound;

    [Test]
    procedure TestExtractAttribValue_HrefBesideHreflang;     { Regression: substring-match bug. 'href' must not match 'hreflang'. }

    [Test]
    procedure TestExtractAttribValueIE;

    [Test]
    procedure TestExtractAttribValueIE_TargetBesideDataTarget; { Regression: 'target' must not match 'data-target'. }

    { Attribute Replacement Tests }
    [Test]
    procedure TestReplaceAttribValue;

    { Tag Data Extraction Tests }
    [Test]
    procedure TestExtractTagsData;

    [Test]
    procedure TestExtractTagsData_Multiple;

    { URL Extraction Tests }
    [Test]
    procedure TestExtractAhrefTags;

    [Test]
    procedure TestExtractAhrefTags_Multiple;

    [Test]
    procedure TestExtractURLs;

    [Test]
    procedure TestExtractURLsText;

    { Link Analysis Tests }
    [Test]
    procedure TestLinkHasNoFollow_True;

    [Test]
    procedure TestLinkHasNoFollow_False;

    [Test]
    procedure TestLinkOpensInNewWind_True;

    [Test]
    procedure TestLinkOpensInNewWind_False;

    { HtmlEscape - expected values from the HTML Living Standard }
    [Test]
    procedure TestHtmlEscape_EachEscapedCharacter;
    [Test]
    procedure TestHtmlEscape_SpecExample;
    [Test]
    procedure TestHtmlEscape_AmpersandIsEscapedFirst;
    [Test]
    procedure TestHtmlEscape_NoSuchCharacter_Unchanged;
    [Test]
    procedure TestHtmlEscape_Empty;
    [Test]
    procedure TestHtmlEscape_UnescapeRoundTrip;

    [Test]
    procedure TestHtmlDecode_WholeEntities;
    [Test]
    procedure TestHtmlDecode_CutNumberAtTheEnd_StaysText;
    [Test]
    procedure TestHtmlDecode_SemicolonFarBehind_StaysText;

    { URL Manipulation Tests }
    [Test]
    procedure TestMakeLinkRelativeToRoot;

    [Test]
    procedure TestColapseUrlDots;

    { Meta/Title Tests }
    [Test]
    procedure TestLineIsMeta_True;

    [Test]
    procedure TestLineIsMeta_False;

    [Test]
    procedure TestLineIsTitle_True;

    [Test]
    procedure TestLineIsTitle_False;

    { Sanitization Tests }
    [Test]
    procedure TestSanitizeText;

    [Test]
    procedure TestIsSafeHtmlChar;

    { HTML Generation Tests }
    [Test]
    procedure TestGenerateHTMLHeader;
  end;


  { Regression tests for the bugs that the review runs of the effort test found.
    The list: C:\Projects\LightSaber\ToDo\Done\Effort test - real bugs, live check.md.
    Every expected value is traced by hand from what the HTML markup means, never from the code under test. }
  [TestFixture]
  TTestHtmlRegression = class
  public
    [Test]
    procedure ExtractAttribValue_UnquotedValue;                { X1a }
    [Test]
    procedure ExtractAttribValue_OtherQuoteKindInsideValue;    { X1b }
    [Test]
    procedure ExtractAttribValue_UnquotedThenQuotedAttribute;  { X1o, HD1 }
    [Test]
    procedure ExtractAttribValue_NameInsideOtherValue;         { X1t }
    [Test]
    procedure ExtractAttribValue_LineBreakAndTab;              { X1j }
    [Test]
    procedure ReplaceAttribValue_UnquotedThenQuotedAttribute;  { X1o }
    [Test]
    procedure ReplaceAttribValue_OtherQuoteKindInsideValue;    { X1b }
    [Test]
    procedure LinkOpensInNewWind_MixedQuotes;                  { X1c }
    [Test]
    procedure ExtractAttribValueIE_UnquotedBeforeOtherAttrib;  { X1c }
    [Test]
    procedure MakeLinkRelativeToRoot_ProtocolRelative;         { X1d }
    [Test]
    procedure MakeLinkRelativeToRoot_RootPage;                 { X1n }
    [Test]
    procedure MakeLinksRelativeToRoot_UpperCaseTags;           { X1l }
    [Test]
    procedure MakeLinksRelativeToRoot_SeveralTags;
    [Test]
    procedure MakeLinksRelativeToRoot_EmptyTag;
    [Test]
    procedure LineIsMeta_MetaWordAbsent;                       { X1e }
    [Test]
    procedure LineIsMeta_NameOnlyInsideContent;                { X1e2 }
    [Test]
    procedure LineIsMeta_ContentBeforeName;                    { X1e3 }
    [Test]
    procedure LinkHasNoFollow_TokenList;                       { X1f }
    [Test]
    procedure GenerateHTMLHeader_EscapesText;                  { X1k }
    [Test]
    procedure ExtractURLsText_Https;                           { X1m }
    [Test]
    procedure ExtractURLsText_QueryAndPort;                    { X1p }
    [Test]
    procedure FixHtmlFormatings_JoinsH6;                       { X1w }
    [Test]
    procedure FixHtmlFormatings_EmptyLineBeforeClosingTag;     { X1v - the Windows path; the POSIX path cannot run here }
  end;

implementation

uses
  LightCore.HTML;

{ Body Extraction Tests }

procedure TTestLightCoreHTML.TestGetBodyFromHtml;
var
  HTML, Body: string;
begin
  HTML:= '<html><head><title>Test</title></head><body>Content here</body></html>';
  Body:= GetBodyFromHtml(HTML);
  Assert.AreEqual('Content here', Body);
end;

procedure TTestLightCoreHTML.TestGetBodyFromHtml_Empty;
var
  HTML, Body: string;
begin
  HTML:= '<html><head></head><body></body></html>';
  Body:= GetBodyFromHtml(HTML);
  Assert.AreEqual('', Body);
end;

procedure TTestLightCoreHTML.TestGetBodyFromHtml_WithAttributes;
var
  HTML, Body: string;
begin
  HTML:= '<html><body class="dark" id="main">Content</body></html>';
  Body:= GetBodyFromHtml(HTML);
  Assert.AreEqual('Content', Body);
end;

procedure TTestLightCoreHTML.TestGetBodyFromHtml_Missing;
var
  Body: string;
begin
  Body:= GetBodyFromHtml('<html><head></head></html>');
  Assert.AreEqual('', Body);
end;

procedure TTestLightCoreHTML.TestGetBodyFromHtml_UppercaseTags;
var
  Body: string;
begin
  Body:= GetBodyFromHtml('<HTML><BODY>Mixed Case</BODY></HTML>');
  Assert.AreEqual('Mixed Case', Body);
end;

{ Tag Stripping Tests }

procedure TTestLightCoreHTML.TestStripAllTags;
var
  Result: string;
begin
  Result:= StripAllTags('<p>Hello <b>World</b></p>');
  Assert.AreEqual('Hello World', Result);
end;

procedure TTestLightCoreHTML.TestStripAllTags_NoTags;
var
  Result: string;
begin
  Result:= StripAllTags('Plain text');
  Assert.AreEqual('Plain text', Result);
end;

procedure TTestLightCoreHTML.TestStripAllTags_NestedTags;
var
  Result: string;
begin
  Result:= StripAllTags('<div><p><span>Nested</span></p></div>');
  Assert.AreEqual('Nested', Result);
end;

{ Line Extraction Tests }

procedure TTestLightCoreHTML.TestExtractLine;
var
  HTML, Line: string;
begin
  HTML:= '<a href="demo"><meta data="img" content="http://example.com/img.jpg"><img src="stuff">';
  Line:= ExtractLine(HTML, '<meta');
  Assert.AreEqual('<meta data="img" content="http://example.com/img.jpg">', Line);
end;

{ Quote Position Tests }

procedure TTestLightCoreHTML.TestFindQuoteStart_DoubleQuotes;
var
  Pos: Integer;
begin
  Pos:= FindQuoteStart('<a href="www.example.com">', 1);
  Assert.AreEqual(9, Pos);
end;

procedure TTestLightCoreHTML.TestFindQuoteStart_SingleQuotes;
var
  Pos: Integer;
begin
  Pos:= FindQuoteStart('<a href=''www.example.com''>', 1);
  Assert.AreEqual(9, Pos);
end;

procedure TTestLightCoreHTML.TestFindQuoteEnd;
var
  Pos: Integer;
begin
  Pos:= FindQuoteEnd('<a href="www.example.com">', 10);  { Start after opening quote }
  Assert.AreEqual(25, Pos);
end;

{ Attribute Extraction Tests }

procedure TTestLightCoreHTML.TestExtractAttribValue_Href;
var
  Value: string;
begin
  Value:= ExtractAttribValue('<a href="http://example.com">', 'href');
  Assert.AreEqual('http://example.com', Value);
end;

procedure TTestLightCoreHTML.TestExtractAttribValue_Src;
var
  Value: string;
begin
  Value:= ExtractAttribValue('<img src="image.jpg" alt="test">', 'src');
  Assert.AreEqual('image.jpg', Value);
end;

procedure TTestLightCoreHTML.TestExtractAttribValue_SingleQuotes;
var
  Value: string;
begin
  Value:= ExtractAttribValue('<a href=''http://example.com''>', 'href');
  Assert.AreEqual('http://example.com', Value);
end;

procedure TTestLightCoreHTML.TestExtractAttribValue_NotFound;
var
  Value: string;
begin
  Value:= ExtractAttribValue('<a href="test">', 'class');
  Assert.AreEqual('', Value);
end;

procedure TTestLightCoreHTML.TestExtractAttribValue_HrefBesideHreflang;
var
  Value: string;
begin
  { Regression: the bare-name lookup used to match 'hreflang' when asked for 'href'. }
  Value:= ExtractAttribValue('<a hreflang="en" href="http://example.com">', 'href');
  Assert.AreEqual('http://example.com', Value);
end;

procedure TTestLightCoreHTML.TestExtractAttribValueIE;
var
  Value: string;
begin
  { IE doesn't always put quotes around attribute values }
  Value:= ExtractAttribValueIE('<a target=_blank>', 'target');
  Assert.AreEqual('_blank', Value);
end;

procedure TTestLightCoreHTML.TestExtractAttribValueIE_TargetBesideDataTarget;
var
  Value: string;
begin
  { Regression: the bare-name lookup used to match 'data-target' when asked for 'target'. }
  Value:= ExtractAttribValueIE('<a data-target="x" target="_blank">', 'target');
  Assert.AreEqual('_blank', Value);
end;

{ Attribute Replacement Tests }

procedure TTestLightCoreHTML.TestReplaceAttribValue;
var
  Tag, Result: string;
begin
  Tag:= '<a href="old-url.com">';
  Result:= ReplaceAttribValue(Tag, 'href', 'new-url.com');
  Assert.AreEqual('<a href="new-url.com">', Result);
end;

{ Tag Data Extraction Tests }

procedure TTestLightCoreHTML.TestExtractTagsData;
var
  TSL: TStringList;
begin
  TSL:= ExtractTagsData('<div>content</div>', 'div');
  try
    Assert.AreEqual(1, TSL.Count);
    Assert.AreEqual('content', TSL[0]);
  finally
    FreeAndNil(TSL);
  end;
end;

procedure TTestLightCoreHTML.TestExtractTagsData_Multiple;
var
  TSL: TStringList;
begin
  TSL:= ExtractTagsData('<div>first</div><div>second</div>', 'div');
  try
    Assert.AreEqual(2, TSL.Count);
    Assert.AreEqual('first', TSL[0]);
    Assert.AreEqual('second', TSL[1]);
  finally
    FreeAndNil(TSL);
  end;
end;

{ URL Extraction Tests }

procedure TTestLightCoreHTML.TestExtractAhrefTags;
var
  TSL: TStringList;
begin
  TSL:= ExtractAhrefTags('<a href="http://example.com">Link</a>');
  try
    Assert.AreEqual(1, TSL.Count);
    Assert.IsTrue(Pos('href', TSL[0]) > 0);
  finally
    FreeAndNil(TSL);
  end;
end;

procedure TTestLightCoreHTML.TestExtractAhrefTags_Multiple;
var
  TSL: TStringList;
begin
  TSL:= ExtractAhrefTags('<a href="url1">L1</a><a href="url2">L2</a>');
  try
    Assert.AreEqual(2, TSL.Count);
  finally
    FreeAndNil(TSL);
  end;
end;

procedure TTestLightCoreHTML.TestExtractURLs;
var
  TSL: TStringList;
begin
  TSL:= ExtractURLs('<a href="http://example.com">Link</a>');
  try
    Assert.AreEqual(1, TSL.Count);
    Assert.AreEqual('http://example.com', TSL[0]);
  finally
    FreeAndNil(TSL);
  end;
end;

procedure TTestLightCoreHTML.TestExtractURLsText;
var
  TSL: TStringList;
  Count: Integer;
begin
  TSL:= TStringList.Create;
  try
    Count:= ExtractURLsText('Visit www.example.com or http://test.com for more.', TSL);
    Assert.AreEqual(2, Count);
    Assert.AreEqual(2, TSL.Count);
  finally
    FreeAndNil(TSL);
  end;
end;

{ Link Analysis Tests }

procedure TTestLightCoreHTML.TestLinkHasNoFollow_True;
begin
  Assert.IsTrue(LinkHasNoFollow('<a href="url" rel="nofollow">'));
end;

procedure TTestLightCoreHTML.TestLinkHasNoFollow_False;
begin
  Assert.IsFalse(LinkHasNoFollow('<a href="url">'));
  Assert.IsFalse(LinkHasNoFollow('<a href="url" rel="follow">'));
end;

procedure TTestLightCoreHTML.TestLinkOpensInNewWind_True;
begin
  Assert.IsTrue(LinkOpensInNewWind('<a href="url" target="_blank">'));
end;

procedure TTestLightCoreHTML.TestLinkOpensInNewWind_False;
begin
  Assert.IsFalse(LinkOpensInNewWind('<a href="url">'));
  Assert.IsFalse(LinkOpensInNewWind('<a href="url" target="_self">'));
end;

{ URL Manipulation Tests }

procedure TTestLightCoreHTML.TestMakeLinkRelativeToRoot;
var
  Result: string;
begin
  { Absolute URL should stay unchanged }
  Result:= MakeLinkRelativeToRoot('/x/master/index.html', 'http://example.com');
  Assert.AreEqual('http://example.com', Result);

  { Empty link should stay empty }
  Result:= MakeLinkRelativeToRoot('/x/master/index.html', '');
  Assert.AreEqual('', Result);
end;

procedure TTestLightCoreHTML.TestColapseUrlDots;
begin
  { RFC 3986, section 5.2.4: a '..' removes the folder before it. Text: https://www.rfc-editor.org/rfc/rfc3986.txt }
  Assert.AreEqual('http://example.com/page',  ColapseUrlDots('http://example.com/../page'));
  Assert.AreEqual('http://example.com/a/b',   ColapseUrlDots('http://example.com/a/b/../b'));
  Assert.AreEqual('http://a/g',               ColapseUrlDots('http://a/b/c/./../../g'), 'The first example of RFC 3986, 5.2.4');
  Assert.AreEqual('mid/6',                    ColapseUrlDots('mid/content=5/../6'),     'The second example of RFC 3986, 5.2.4');
  Assert.AreEqual('http://a/b/',              ColapseUrlDots('http://a/b/c/..'),        'A path that ends in ".." names a folder');
  Assert.AreEqual('//cdn.x.com/g',            ColapseUrlDots('//cdn.x.com/a/../g'),     'The host is not a folder');
  Assert.AreEqual('http://a/g..',             ColapseUrlDots('http://a/g..'),           'Only a whole segment is a dot segment');

  { Only the path: the query and the fragment are data }
  Assert.AreEqual('http://a/c?x=/../y#/./z',  ColapseUrlDots('http://a/b/../c?x=/../y#/./z'));

  { A relative reference keeps the '..' that has no folder before it: only the base it is resolved against knows where it points }
  Assert.AreEqual('../img/a.jpg',             ColapseUrlDots('../img/a.jpg'));
  Assert.AreEqual('../a.jpg',                 ColapseUrlDots('x/../../a.jpg'));
  Assert.AreEqual('a.jpg',                    ColapseUrlDots('images/../a.jpg'));
  Assert.AreEqual('a.jpg',                    ColapseUrlDots('./a.jpg'));
  Assert.AreEqual('/a.jpg',                   ColapseUrlDots('/../a.jpg'),              'A rooted path cannot climb above the root');
  Assert.AreEqual('www.x.com/b',              ColapseUrlDots('www.x.com/a/../b'),       'No scheme: a relative reference');
  Assert.AreEqual('',                         ColapseUrlDots(''));
end;

{ Meta/Title Tests }

procedure TTestLightCoreHTML.TestLineIsMeta_True;
begin
  Assert.IsTrue(LineIsMeta('<meta name="Keywords" content="test">', 'Keywords'));
  Assert.IsTrue(LineIsMeta('<meta name="description" content="test desc">', 'description'));
end;

procedure TTestLightCoreHTML.TestLineIsMeta_False;
begin
  Assert.IsFalse(LineIsMeta('<p>Not a meta tag</p>', 'Keywords'));
  Assert.IsFalse(LineIsMeta('<meta name="other" content="test">', 'Keywords'));
end;

procedure TTestLightCoreHTML.TestLineIsTitle_True;
begin
  Assert.IsTrue(LineIsTitle('<title>My Page Title</title>'));
end;

procedure TTestLightCoreHTML.TestLineIsTitle_False;
begin
  Assert.IsFalse(LineIsTitle('<p>Not a title</p>'));
  Assert.IsFalse(LineIsTitle('<title>Incomplete'));
end;

{ Sanitization Tests }

procedure TTestLightCoreHTML.TestSanitizeText;
var
  Result: UTF8String;
begin
  { Spaces should become + }
  Result:= SanitizeText('hello world');
  Assert.IsTrue(Pos('+', string(Result)) > 0);

  { Safe characters should stay unchanged }
  Result:= SanitizeText('abc123');
  Assert.AreEqual(UTF8String('abc123'), Result);
end;

procedure TTestLightCoreHTML.TestIsSafeHtmlChar;
begin
  { Alphanumeric are safe }
  Assert.IsTrue(IsSafeHtmlChar(Ord('a')));
  Assert.IsTrue(IsSafeHtmlChar(Ord('Z')));
  Assert.IsTrue(IsSafeHtmlChar(Ord('5')));

  { Special safe chars }
  Assert.IsTrue(IsSafeHtmlChar(Ord('!')));
  Assert.IsTrue(IsSafeHtmlChar(Ord('_')));
  Assert.IsTrue(IsSafeHtmlChar(Ord('-')));
  Assert.IsTrue(IsSafeHtmlChar(Ord('.')));

  { Unsafe chars }
  Assert.IsFalse(IsSafeHtmlChar(Ord(' ')));
  Assert.IsFalse(IsSafeHtmlChar(Ord('<')));
  Assert.IsFalse(IsSafeHtmlChar(Ord('>')));
end;

{ HTML Generation Tests }

procedure TTestLightCoreHTML.TestGenerateHTMLHeader;
var
  Header: string;
begin
  Header:= GenerateHTMLHeader('Test Title', 'Description', 'key1,key2', 'style.css');
  Assert.IsTrue(Pos('<title>Test Title</title>', Header) > 0);
  Assert.IsTrue(Pos('Description', Header) > 0);
  Assert.IsTrue(Pos('key1,key2', Header) > 0);
  Assert.IsTrue(Pos('style.css', Header) > 0);
  Assert.IsTrue(Pos('<body>', Header) > 0);
end;


{---------------------------------------------------------------------------------------------------------------
   HtmlEscape

   Outside source: the HTML Living Standard, "escaping a string" (section "Serializing HTML fragments"),
   https://html.spec.whatwg.org/multipage/parsing.html#escapingString :
     Replace "&" by "&amp;"; U+00A0 by "&nbsp;"; "<" by "&lt;"; ">" by "&gt;"; in attribute mode '"' by "&quot;".
   The entity names and code points: https://html.spec.whatwg.org/multipage/named-characters.html
   Quoted word for word in UnitTesting\Expected - HtmlEscape.txt.
   HtmlEscape serves text AND double-quoted attribute values, so its expected set is the attribute mode.
   Not tested: U+00A0 -> &nbsp;. The standard escapes it to keep the character visible in the source;
   HtmlEscape does not escape it, by design (its header comment lists only &<>").
---------------------------------------------------------------------------------------------------------------}
TYPE
  TEscapeEntry = record
    Ch: Char;
    Entity: string;
  end;

CONST
  EXPECTED_ESCAPES: array[0..3] of TEscapeEntry = (
    (Ch: '&'; Entity: '&amp;'),     { U+0026 }
    (Ch: '<'; Entity: '&lt;'),      { U+003C }
    (Ch: '>'; Entity: '&gt;'),      { U+003E }
    (Ch: '"'; Entity: '&quot;'));   { U+0022, attribute mode }


procedure TTestLightCoreHTML.TestHtmlEscape_EachEscapedCharacter;
var
  Entry: TEscapeEntry;
begin
  for Entry in EXPECTED_ESCAPES do
    begin
      Assert.AreEqual(Entry.Entity, HtmlEscape(Entry.Ch), 'The character ' + Entry.Ch + ' alone');
      Assert.AreEqual('x' + Entry.Entity + 'y' + Entry.Entity, HtmlEscape('x' + Entry.Ch + 'y' + Entry.Ch), 'Every occurrence of ' + Entry.Ch + ' must be escaped');
    end;
end;


{ The example of UnitTesting\Expected - HtmlEscape.txt, attribute mode. The apostrophe is escaped in neither mode of the standard. }
procedure TTestLightCoreHTML.TestHtmlEscape_SpecExample;
begin
  Assert.AreEqual('a&lt;b &amp; &quot;c&quot; ''d''', HtmlEscape('a<b & "c" ''d'''));
end;


{ "&" is replaced first, so the "&" of an entity that is already in the text is escaped too, and the entities added later are not escaped twice }
procedure TTestLightCoreHTML.TestHtmlEscape_AmpersandIsEscapedFirst;
begin
  Assert.AreEqual('&amp;lt;',     HtmlEscape('&lt;'), 'Text that already holds an entity');
  Assert.AreEqual('&lt;&amp;&gt;', HtmlEscape('<&>'),  'Entities added by the later steps must not be escaped again');
end;


procedure TTestLightCoreHTML.TestHtmlEscape_NoSuchCharacter_Unchanged;
CONST
  Plain = 'Plain text 123, with an apostrophe''s and a slash /';
begin
  Assert.AreEqual(Plain, HtmlEscape(Plain));
end;


procedure TTestLightCoreHTML.TestHtmlEscape_Empty;
begin
  Assert.AreEqual('', HtmlEscape(''));
end;


procedure TTestLightCoreHTML.TestHtmlEscape_UnescapeRoundTrip;
CONST
  Mixed = 'if a<b && c>"d" then ''e'' &lt; &amp;';
begin
  Assert.AreEqual(Mixed, HtmlUnescape(HtmlEscape(Mixed)));
end;


procedure TTestLightCoreHTML.TestHtmlDecode_WholeEntities;
begin
  Assert.AreEqual('',                HtmlDecode(''));
  Assert.AreEqual('plain; text',     HtmlDecode('plain; text'));
  Assert.AreEqual('<a> & "b" ''c''', HtmlDecode('&lt;a&gt; &amp; &quot;b&quot; &apos;c&#39;'));
  Assert.AreEqual('it''s',           HtmlDecode('it&#x27;s'), 'A hexadecimal number');
  Assert.AreEqual(#$D83D#$DE00,      HtmlDecode('&#128512;'), 'A number above $FFFF gives two characters');
  Assert.AreEqual('&#39;',           HtmlDecode('&amp;#39;'), 'Decoded once, not twice');
  Assert.AreEqual('a&nbsp;b',        HtmlDecode('a&nbsp;b'),  'An entity that it does not know stays');
end;


{ A text cut in the middle of an entity. TNetEncoding.HTML.Decode alone reads and writes behind the end of the string here }
procedure TTestLightCoreHTML.TestHtmlDecode_CutNumberAtTheEnd_StaysText;
begin
  Assert.AreEqual('it&#39',    HtmlDecode('it&#39'));
  Assert.AreEqual('&#',        HtmlDecode('&#'));
  Assert.AreEqual('a''b &#82', HtmlDecode('a&#39;b &#82'), 'A whole entity before the cut one is still decoded');
  Assert.AreEqual('&#1 &#2',   HtmlDecode('&#1 &#2'));
  Assert.AreEqual('it&am',     HtmlDecode('it&am'), 'A cut name');
end;


procedure TTestLightCoreHTML.TestHtmlDecode_SemicolonFarBehind_StaysText;
begin
  Assert.AreEqual('it&#39 is; it', HtmlDecode('it&#39 is; it'));
  Assert.AreEqual('it&#39 & more', HtmlDecode('it&#39 &amp; more'));
end;




{ TTestHtmlRegression }

procedure TTestHtmlRegression.ExtractAttribValue_UnquotedValue;
begin
  Assert.AreEqual('_blank', ExtractAttribValue('<a target=_blank>', 'target'));
  Assert.AreEqual('/x', ExtractAttribValue('<a href=/x>', 'href'));
end;

procedure TTestHtmlRegression.ExtractAttribValue_OtherQuoteKindInsideValue;
begin
  Assert.AreEqual('Gabriel''s book', ExtractAttribValue('<img alt="Gabriel''s book">', 'alt'));
  Assert.AreEqual('say "hi"', ExtractAttribValue('<img alt=''say "hi"''>', 'alt'));
end;

procedure TTestHtmlRegression.ExtractAttribValue_UnquotedThenQuotedAttribute;
begin
  Assert.AreEqual('x', ExtractAttribValue('<a href=x class="test">', 'href'));
  Assert.AreEqual('pic.png', ExtractAttribValue('<IMG src=pic.png alt="Photo">', 'src'));
end;

procedure TTestHtmlRegression.ExtractAttribValue_NameInsideOtherValue;
begin
  Assert.AreEqual('/x', ExtractAttribValue('<a title="href=bad" href="/x">', 'href'));
  Assert.AreEqual('/y', ExtractAttribValue('<a title="see href=x" href="/y">', 'href'));
end;

procedure TTestHtmlRegression.ExtractAttribValue_LineBreakAndTab;
begin
  Assert.AreEqual('x', ExtractAttribValue('<a class="c"'+ #13#10+ 'href="x">', 'href'));
  Assert.AreEqual('x', ExtractAttribValue('<a href'+ #9+ '="x">', 'href'));
  Assert.AreEqual('p.png', ExtractAttribValue('<img src="p.png">', ' src'));   { Name with a leading space, as AID passes it }
end;

procedure TTestHtmlRegression.ReplaceAttribValue_UnquotedThenQuotedAttribute;
begin
  Assert.AreEqual('<IMG src="NEW" alt="Photo">', ReplaceAttribValue('<IMG src=pic.png alt="Photo">', 'src', 'NEW'));
end;

procedure TTestHtmlRegression.ReplaceAttribValue_OtherQuoteKindInsideValue;
begin
  Assert.AreEqual('<img alt="X">', ReplaceAttribValue('<img alt="Gabriel''s book">', 'alt', 'X'));
end;

procedure TTestHtmlRegression.LinkOpensInNewWind_MixedQuotes;
begin
  Assert.IsTrue(LinkOpensInNewWind('<a target=''_blank'' href="x">'));
end;

procedure TTestHtmlRegression.ExtractAttribValueIE_UnquotedBeforeOtherAttrib;
begin
  Assert.AreEqual('_blank', ExtractAttribValueIE('<a target=_blank href="x">', 'target'));
  Assert.AreEqual('_blank', ExtractAttribValueIE('<a target=_blank class=x>', 'target'));
end;

procedure TTestHtmlRegression.MakeLinkRelativeToRoot_ProtocolRelative;
begin
  { '//host/path' points to another host: there is nothing to make relative }
  Assert.AreEqual('//cdn.example.com/lib.js', MakeLinkRelativeToRoot('/x/master/index.html', '//cdn.example.com/lib.js'));
end;

procedure TTestHtmlRegression.MakeLinkRelativeToRoot_RootPage;
begin
  { A page in the site root reaches /x/a.html as x/a.html }
  Assert.AreEqual('x/a.html', MakeLinkRelativeToRoot('/index.html', '/x/a.html'));
  { The documented case of the header comment stays as it is }
  Assert.AreEqual('../../x/slave/index2.html', MakeLinkRelativeToRoot('/x/master/index.html', '/x/slave/index2.html'));
end;

procedure TTestHtmlRegression.MakeLinksRelativeToRoot_UpperCaseTags;
begin
  { Depth of /a/b/p.html is 2, so /x becomes ../../x }
  Assert.AreEqual('<A HREF="../../x">t</A>',     MakeLinksRelativeToRoot('<A HREF="/x">t</A>', '/a/b/p.html'));
  Assert.AreEqual('<IMG SRC="../../i.png">',     MakeLinksRelativeToRoot('<IMG SRC="/i.png">', '/a/b/p.html'));
end;

procedure TTestHtmlRegression.MakeLinksRelativeToRoot_SeveralTags;
begin
  Assert.AreEqual('<a href="../../x">1</a><img src="../../i.png"><a href="../../y">2</a><img src="../../j.png"><p>end</p>',
                  MakeLinksRelativeToRoot('<a href="/x">1</a><img src="/i.png"><a href="/y">2</a><img src="/j.png"><p>end</p>', '/a/b/p.html'));
end;

procedure TTestHtmlRegression.MakeLinksRelativeToRoot_EmptyTag;
CONST
  Body = '<a >see href="/x"></a><p>end</p>';
begin
  { The tag ends at its first '>'. The text behind it is no attribute }
  Assert.AreEqual(Body, MakeLinksRelativeToRoot(Body, '/a/b/p.html'));
end;

procedure TTestHtmlRegression.LineIsMeta_MetaWordAbsent;
begin
  Assert.IsFalse(LineIsMeta('<link name="Keywords" content="x">', 'Keywords'));
end;

procedure TTestHtmlRegression.LineIsMeta_NameOnlyInsideContent;
begin
  Assert.IsFalse(LineIsMeta('<meta name="description" content="Best keywords tool">', 'Keywords'));
end;

procedure TTestHtmlRegression.LineIsMeta_ContentBeforeName;
begin
  Assert.IsTrue(LineIsMeta('<meta content="x" name="Keywords">', 'Keywords'));
end;

procedure TTestHtmlRegression.LinkHasNoFollow_TokenList;
begin
  { rel holds a space-separated list of link types }
  Assert.IsTrue (LinkHasNoFollow('<a href="u" rel="nofollow noopener">'));
  Assert.IsTrue (LinkHasNoFollow('<a href="u" rel="noopener NoFollow">'));
  Assert.IsFalse(LinkHasNoFollow('<a href="u" rel="noopener">'));
end;

procedure TTestHtmlRegression.GenerateHTMLHeader_EscapesText;
var
  Header: string;
begin
  Header:= GenerateHTMLHeader('Tom & Jerry', 'The "best" tool', 'a<b', 'x.css');
  Assert.IsTrue(Pos('<title>Tom &amp; Jerry</title>', Header) > 0, Header);
  Assert.IsTrue(Pos('content="The &quot;best&quot; tool"', Header) > 0, Header);
  Assert.IsTrue(Pos('content="a&lt;b"', Header) > 0, Header);
end;

procedure TTestHtmlRegression.ExtractURLsText_Https;
var
  TSL: TStringList;
begin
  TSL:= TStringList.Create;
  TRY
    Assert.AreEqual(1, ExtractURLsText('see https://example.com/p now', TSL));
    Assert.AreEqual('https://example.com/p', TSL[0]);

    TSL.Clear;
    Assert.AreEqual(1, ExtractURLsText('go https://www.x.com/p end', TSL));
    Assert.AreEqual('https://www.x.com/p', TSL[0]);
  FINALLY
    FreeAndNil(TSL);
  END;
end;

procedure TTestHtmlRegression.ExtractURLsText_QueryAndPort;
var
  TSL: TStringList;
begin
  TSL:= TStringList.Create;
  TRY
    Assert.AreEqual(1, ExtractURLsText('go http://x.com/a?b=1&c=2 end', TSL));
    Assert.AreEqual('http://x.com/a?b=1&c=2', TSL[0]);

    TSL.Clear;
    Assert.AreEqual(1, ExtractURLsText('go http://x.com:8080/p end', TSL));
    Assert.AreEqual('http://x.com:8080/p', TSL[0]);

    { The colon that ends a sentence is not part of the URL }
    TSL.Clear;
    Assert.AreEqual(1, ExtractURLsText('see www.x.com: now', TSL));
    Assert.AreEqual('www.x.com', TSL[0]);
  FINALLY
    FreeAndNil(TSL);
  END;
end;

procedure TTestHtmlRegression.FixHtmlFormatings_JoinsH6;
var
  Body: TStringList;
begin
  Body:= TStringList.Create;
  TRY
    Body.Add('<h6>Title');
    Body.Add('</h6>');
    Assert.AreEqual('<h6>Title</h6>', FixHtmlFormatings(Body));
  FINALLY
    FreeAndNil(Body);
  END;
end;

procedure TTestHtmlRegression.FixHtmlFormatings_EmptyLineBeforeClosingTag;
var
  Body: TStringList;
begin
  { The closing tag takes the place of ONE line break: the empty line is consumed, 'abc' keeps its own line }
  Body:= TStringList.Create;
  TRY
    Body.Add('abc');
    Body.Add('');
    Body.Add('</p>');
    Assert.AreEqual('abc'+ sLineBreak+ '</p>', FixHtmlFormatings(Body));
  FINALLY
    FreeAndNil(Body);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLightCoreHTML);
  TDUnitX.RegisterTestFixture(TTestHtmlRegression);

end.
