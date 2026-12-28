unit Test.FormPower;

{=============================================================================================================
   Unit tests for TPowerSettings (LightVcl.Common.Hw.CpuMonitor).
   Tests CpuIsBusy logic, default values, and Reset behavior.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  LightVcl.Common.Hw.CpuMonitor,
  FormPower;

type
  [TestFixture]
  TTestPowerSettings = class
  private
    FSettings: TPowerSettings;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { CpuIsBusy Tests }
    [Test]
    procedure TestCpuIsBusy_FalseWhenBelowThreshold;

    [Test]
    procedure TestCpuIsBusy_TrueWhenAboveThreshold;

    [Test]
    procedure TestCpuIsBusy_TrueWhenAtThreshold;

    [Test]
    procedure TestCpuIsBusy_BatteryCheckDisabled;

    { BusyReason Tests }
    [Test]
    procedure TestBusyReason_EmptyWhenNotBusy;

    [Test]
    procedure TestBusyReason_NamesLoadAndLimit;

    { Default Values }
    [Test]
    procedure TestDefaultValues;

    { Reset }
    [Test]
    procedure TestReset;

    { Text of the battery label. No window is created: it is a class function }
    [Test]
    [TestCase('Unknown', '-1,No battery detected.')]
    [TestCase('Full'   , '100,Battery left: 100%')]
    [TestCase('Empty'  , '0,Battery left: 0%')]
    procedure TestBatteryCaption(Percent: Integer; CONST Expected: string);
  end;

implementation


procedure TTestPowerSettings.Setup;
begin
  FSettings:= TPowerSettings.Create;
end;


procedure TTestPowerSettings.TearDown;
begin
  FreeAndNil(FSettings);
end;


{ CpuIsBusy Tests }

procedure TTestPowerSettings.TestCpuIsBusy_FalseWhenBelowThreshold;
begin
  FSettings.CheckBatteries:= FALSE;
  FSettings.HighCpuThreshold:= 100;
  FSettings.LastCpuUsage:= 50;

  Assert.IsFalse(FSettings.CpuIsBusy,
    'CpuIsBusy should return False when CPU usage is below threshold');
end;


procedure TTestPowerSettings.TestCpuIsBusy_TrueWhenAboveThreshold;
begin
  FSettings.CheckBatteries:= FALSE;
  FSettings.HighCpuThreshold:= 50;
  FSettings.LastCpuUsage:= 80;

  Assert.IsTrue(FSettings.CpuIsBusy,
    'CpuIsBusy should return True when CPU usage is above threshold');
end;


procedure TTestPowerSettings.TestCpuIsBusy_TrueWhenAtThreshold;
begin
  FSettings.CheckBatteries:= FALSE;
  FSettings.HighCpuThreshold:= 50;
  FSettings.LastCpuUsage:= 50;

  Assert.IsTrue(FSettings.CpuIsBusy,
    'CpuIsBusy should return True when CPU usage equals threshold');
end;


procedure TTestPowerSettings.TestCpuIsBusy_BatteryCheckDisabled;
begin
  FSettings.CheckBatteries:= FALSE;
  FSettings.HighCpuThreshold:= 100;
  FSettings.LastCpuUsage:= 0;

  Assert.IsFalse(FSettings.CpuIsBusy,
    'CpuIsBusy should return False when battery check is disabled and CPU is low');
end;


{ BusyReason Tests }

procedure TTestPowerSettings.TestBusyReason_EmptyWhenNotBusy;
begin
  FSettings.CheckBatteries:= FALSE;
  FSettings.HighCpuThreshold:= 80;
  FSettings.LastCpuUsage:= 79;

  Assert.AreEqual('', FSettings.BusyReason, 'No reason when the load is below the limit and the battery check is off');
end;


procedure TTestPowerSettings.TestBusyReason_NamesLoadAndLimit;
begin
  FSettings.CheckBatteries:= FALSE;
  FSettings.HighCpuThreshold:= 80;
  FSettings.LastCpuUsage:= 93;

  Assert.Contains(FSettings.BusyReason, '93%', 'The reason must give the measured load');
  Assert.Contains(FSettings.BusyReason, '80%', 'The reason must give the limit');
end;


{ Default Values }

procedure TTestPowerSettings.TestDefaultValues;
begin
  Assert.AreEqual(TRUE, FSettings.CheckBatteries, 'Default CheckBatteries should be True');
  Assert.AreEqual(FALSE, FSettings.NotifyPowerChange, 'Default NotifyPowerChange should be False');
  Assert.AreEqual(80, FSettings.HighCpuThreshold, 'Default HighCpuThreshold should be 80');
  Assert.AreEqual(0, FSettings.LastCpuUsage, 'Default LastCpuUsage should be 0');
end;


{ Reset }

procedure TTestPowerSettings.TestReset;
begin
  FSettings.HighCpuThreshold:= 50;
  FSettings.CheckBatteries:= FALSE;

  FSettings.Reset;

  Assert.AreEqual(80, FSettings.HighCpuThreshold, 'HighCpuThreshold should be 80 after Reset');
  Assert.AreEqual(TRUE, FSettings.CheckBatteries, 'CheckBatteries should be True after Reset');
end;


procedure TTestPowerSettings.TestBatteryCaption(Percent: Integer; CONST Expected: string);
begin
  Assert.AreEqual(Expected, Trim(TfrmPower.BatteryCaption(Percent)));
end;


initialization
  TDUnitX.RegisterTestFixture(TTestPowerSettings);

end.
