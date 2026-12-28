unit Test.LightVcl.Visual.MsgDispatcher;

{=============================================================================================================
   Unit tests for LightVcl.Visual.MsgDispatcher.pas
   The control has no parent, so nothing comes on screen. The label is found through Components, because its field is private.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils, System.Classes,
  Vcl.StdCtrls,
  LightVcl.Visual.MsgDispatcher;

type
  [TestFixture]
  TTestMsgDispatcher = class
  private
    FBar: TMsgDispatcher;
    function shownText: string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestCreate_ShowsTheWelcomeMessage;
    [Test]
    procedure TestAddMessage_WaitsBehindTheWelcomeMessage;
    [Test]
    procedure TestAddMessage_EmptyList_ShownAtOnce;
  end;


implementation


procedure TTestMsgDispatcher.Setup;
begin
  FBar:= TMsgDispatcher.Create(NIL);
end;


procedure TTestMsgDispatcher.TearDown;
begin
  FreeAndNil(FBar);
end;


function TTestMsgDispatcher.shownText: string;
VAR i: Integer;
begin
  for i:= 0 to FBar.ComponentCount-1 do
    if FBar.Components[i] is TLabel
    then EXIT(TLabel(FBar.Components[i]).Caption);
  Result:= 'No label found';
end;


procedure TTestMsgDispatcher.TestCreate_ShowsTheWelcomeMessage;
begin
  Assert.AreEqual('TUTORIAL PANEL - Hints and tutorial messages will be displayed here.', shownText);
end;


procedure TTestMsgDispatcher.TestAddMessage_WaitsBehindTheWelcomeMessage;
begin
  FBar.AddMessage('Second');
  Assert.StartsWith('TUTORIAL PANEL', shownText);
end;


procedure TTestMsgDispatcher.TestAddMessage_EmptyList_ShownAtOnce;
begin
  FBar.ClearMessages;
  FBar.AddMessage('First');
  Assert.AreEqual('First', shownText);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestMsgDispatcher);

end.
