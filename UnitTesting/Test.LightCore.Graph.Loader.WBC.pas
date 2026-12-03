unit Test.LightCore.Graph.Loader.WBC;

{=============================================================================================================
   2026.12.03
   Unit tests for LightCore.Graph.Loader.WBC.pas
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.IOUtils;

type
  [TestFixture]
  TTestWbcLoader = class
  public
    [Test]
    procedure LoadFromFile_MissingFile_ReturnsFalseAndLogs;
  end;

implementation

uses
  LightCore.AppData,
  LightCore.Graph.Loader.WBC;


{ A missing file is caused by the environment, not by a bug: LoadFromFile must report it in the Release build too (an Assert is stripped there) }
procedure TTestWbcLoader.LoadFromFile_MissingFile_ReturnsFalseAndLogs;
var
  Missing: string;
  Wbc: TWbcObj;
begin
  Assert.IsNotNull(AppDataCore, 'The test program has no AppDataCore');
  Missing:= TPath.Combine(TPath.GetTempPath, 'NoSuchFile_'+ TGUID.NewGuid.ToString+ '.wbc');
  Assert.IsFalse(FileExists(Missing), 'Test data: the file must not exist');

  Wbc:= TWbcObj.Create;
  try
    Assert.IsFalse(Wbc.LoadFromFile(Missing), 'A missing file must give FALSE');
    Assert.AreEqual(0, Wbc.Count, 'A missing file holds no image');
  finally
    FreeAndNil(Wbc);
  end;
  Assert.IsTrue(Pos(Missing, AppDataCore.RamLog.GetAsText) > 0, 'The log must name the missing file');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestWbcLoader);

end.
