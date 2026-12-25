unit Test.MonitorHelper;

{=============================================================================================================
   Unit tests for External\MonitorHelper.pas

   MonitorHelper declares its own copy of the Windows DEVMODE record (_devicemode) and reads a TDeviceMode of
   Winapi.Windows through it (Pdevicemode(@devMode)^). The two layouts must be the same: the tests compare the
   size and the offsets of the fields against the record of Winapi.Windows.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Winapi.Windows, Winapi.MultiMon, System.SysUtils, Vcl.Forms,
  MonitorHelper;

type
  [TestFixture]
  TTestMonitorHelper = class
  public
    [Test]
    procedure DeviceMode_HasTheSizeOfTheWindowsRecord;
    [Test]
    procedure DeviceMode_FieldsAreAtTheWindowsOffsets;
    [Test]
    procedure DeviceID_IsTheMonitorOnTheOutputOfItsHandle;
  end;

implementation


procedure TTestMonitorHelper.DeviceMode_HasTheSizeOfTheWindowsRecord;
begin
  Assert.AreEqual(Integer(SizeOf(TDeviceMode)), Integer(SizeOf(devicemode)), 'SizeOf(devicemode) against SizeOf(Winapi.Windows.TDeviceMode)');
end;


procedure TTestMonitorHelper.DeviceMode_FieldsAreAtTheWindowsOffsets;
VAR
  Win: TDeviceMode;
  Own: devicemode;

  function winOfs(Field: Pointer): Integer;
  begin
    Result:= Integer(NativeUInt(Field) - NativeUInt(@Win));
  end;

  function ownOfs(Field: Pointer): Integer;
  begin
    Result:= Integer(NativeUInt(Field) - NativeUInt(@Own));
  end;

begin
  Assert.AreEqual(winOfs(@Win.dmFields),             ownOfs(@Own.dmFields),                    'dmFields');
  Assert.AreEqual(winOfs(@Win.dmOrientation),        ownOfs(@Own.union1),                      'the union that starts with dmOrientation');
  Assert.AreEqual(winOfs(@Win.dmColor),              ownOfs(@Own.dmColor),                     'dmColor');
  Assert.AreEqual(winOfs(@Win.dmCollate),            ownOfs(@Own.dmCollate),                   'dmCollate');
  Assert.AreEqual(winOfs(@Win.dmFormName),           ownOfs(@Own.dmFormName),                  'dmFormName');
  Assert.AreEqual(winOfs(@Win.dmBitsPerPel),         ownOfs(@Own.dmBitsPerPel),                'dmBitsPerPel');
  Assert.AreEqual(winOfs(@Win.dmPelsWidth),          ownOfs(@Own.dmPelsWidth),                 'dmPelsWidth');
  Assert.AreEqual(winOfs(@Win.dmPelsHeight),         ownOfs(@Own.dmPelsHeight),                'dmPelsHeight');
  Assert.AreEqual(winOfs(@Win.dmDisplayFrequency),   ownOfs(@Own.dmDisplayFrequency),          'dmDisplayFrequency');
  Assert.AreEqual(winOfs(@Win.dmPanningHeight),      ownOfs(@Own.dmPanningHeight),             'dmPanningHeight');
end;


{ Windows names a monitor after its output: '\\.\DISPLAY1\Monitor0' is connected to '\\.\DISPLAY1'.
  So the name proves that each monitor was looked up on its own output. With one screen the old lookup could pass too. }
procedure TTestMonitorHelper.DeviceID_IsTheMonitorOnTheOutputOfItsHandle;
VAR
  Info: TMonitorInfoEx;
  Output: string;
begin
  Assert.IsTrue(Screen.MonitorCount > 0, 'Precondition: at least one monitor');
  for VAR i:= 0 to Screen.MonitorCount-1 DO
   begin
    Info.cbSize:= SizeOf(Info);
    Assert.IsTrue(GetMonitorInfo(Screen.Monitors[i].Handle, @Info), 'GetMonitorInfo');
    Output:= Info.szDevice;
    Assert.StartsWith(Output+ '\', Screen.Monitors[i].FriendlyName);
    Assert.StartsWith('MONITOR\', Screen.Monitors[i].DeviceID);
   end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestMonitorHelper);

end.
