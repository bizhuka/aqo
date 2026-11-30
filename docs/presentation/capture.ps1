<#
.SYNOPSIS
  Saves a screenshot of the active window (default) or of the whole screen to a PNG file.

.DESCRIPTION
  Made to be started from the Windows "Run" dialog (Win+R), so that the SAP GUI window
  gets the focus back before the picture is taken:

    powershell -WindowStyle Hidden -ExecutionPolicy Bypass -File "<path>\capture.ps1" -Name 04_compare_versions

  The file is written to .\screenshots\<Name>.png next to this script (or to -Dir).

.PARAMETER Name
  File name without extension, e.g. 04_compare_versions
.PARAMETER Dir
  Target folder. Default: screenshots folder next to the script
.PARAMETER Delay
  Seconds to wait before the capture (time for the Run dialog to close). Default 2
.PARAMETER FullScreen
  Capture the whole primary screen instead of the active window
#>
param(
    [Parameter(Mandatory = $true)][string]$Name,
    [string]$Dir = (Join-Path $PSScriptRoot 'screenshots'),
    [double]$Delay = 2,
    [switch]$FullScreen
)

Add-Type -AssemblyName System.Drawing
Add-Type -AssemblyName System.Windows.Forms
Add-Type @'
using System;
using System.Runtime.InteropServices;
public static class AqoWin {
    [StructLayout(LayoutKind.Sequential)]
    public struct RECT { public int Left, Top, Right, Bottom; }
    [DllImport("user32.dll")] public static extern IntPtr GetForegroundWindow();
    [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr hWnd, out RECT rect);
    [DllImport("user32.dll")] public static extern bool SetProcessDPIAware();
}
'@

[AqoWin]::SetProcessDPIAware() | Out-Null
Start-Sleep -Milliseconds ([int]($Delay * 1000))

if ($FullScreen) {
    $bounds = [System.Windows.Forms.Screen]::PrimaryScreen.Bounds
} else {
    $rect = New-Object AqoWin+RECT
    [AqoWin]::GetWindowRect([AqoWin]::GetForegroundWindow(), [ref]$rect) | Out-Null
    $bounds = [System.Drawing.Rectangle]::FromLTRB($rect.Left, $rect.Top, $rect.Right, $rect.Bottom)
}

New-Item -ItemType Directory -Force -Path $Dir | Out-Null
$file = Join-Path $Dir ($Name + '.png')

$bitmap = New-Object System.Drawing.Bitmap $bounds.Width, $bounds.Height
$graphics = [System.Drawing.Graphics]::FromImage($bitmap)
$graphics.CopyFromScreen($bounds.Location, [System.Drawing.Point]::Empty, $bounds.Size)
$bitmap.Save($file, [System.Drawing.Imaging.ImageFormat]::Png)
$graphics.Dispose()
$bitmap.Dispose()
