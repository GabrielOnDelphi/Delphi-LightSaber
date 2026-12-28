# WHAT: runs one test EXE and writes its console output to a file. Started on the hidden Windows desktop, it runs the tests that show a window.
# CALLER: UnitTesting\Run-Tests.ps1, and Claude for a single window test, both through the helper that makes the hidden desktop:
#   powershell -NoProfile -File "C:\AI\Tools\GUI driving\Start-HiddenDesktop.ps1" -Script "C:\Projects\LightSaber\UnitTesting\Run-TestHidden.ps1" -Arguments "-Exe 'C:\Projects\LightSaber\UnitTesting\Tests_LightVcl.Forms.exe' -OutFile 'C:\Projects\LightSaber\Temp\one test.txt' -ExeArgs '--run:Test.FormRichLog.TTestFormRichLog'"
# Exit code: the exit code of the test EXE; 99 = the EXE ran longer than -TimeoutMinutes and was killed.
param(
    [Parameter(Mandatory)][string]$Exe,
    [Parameter(Mandatory)][string]$OutFile,
    [string]$ExeArgs = '',
    [int]$TimeoutMinutes = 20
)
$ErrorActionPreference = 'Stop'

$startParams = @{
    FilePath               = $Exe
    WorkingDirectory       = (Split-Path $Exe -Parent)
    RedirectStandardOutput = $OutFile
    RedirectStandardError  = [IO.Path]::ChangeExtension($OutFile, $null).TrimEnd('.') + ' - stderr.txt'
    NoNewWindow            = $true
    PassThru               = $true
}
if ($ExeArgs -ne '') { $startParams.ArgumentList = $ExeArgs }

$proc = Start-Process @startParams
$null = $proc.Handle   # Without this read, ExitCode stays empty after WaitForExit
if (-not $proc.WaitForExit($TimeoutMinutes * 60 * 1000)) { $proc.Kill(); exit 99 }
exit $proc.ExitCode
