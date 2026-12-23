@echo off
chcp 65001 >nul
title CAI DAT TU DONG ELECTRIC TOOLS PRO FOR AUTOCAD - NGOCBACH@GMAIL.COM
set "BAT_SELF=%~f0"
set "BAT_DIR=%~dp0"
powershell -NoProfile -ExecutionPolicy Bypass -Command "$l = Get-Content -LiteralPath $env:BAT_SELF -Encoding UTF8; $i = [Array]::IndexOf($l, ('#__PS_' + 'BEGIN__')); & ([scriptblock]::Create(($l[($i+1)..($l.Count-1)] -join [Environment]::NewLine)))"
echo.
pause
exit /b
#__PS_BEGIN__
$ErrorActionPreference = 'Continue'
$nl = [Environment]::NewLine
$utf8NoBom = New-Object System.Text.UTF8Encoding($false)

# 1. Xac dinh thu muc goc ELECTRIC_TOOLS & file runtime nhe (electric_tools.lsp)
$elecDir = $env:BAT_DIR.TrimEnd('\', '/')
function Find-RuntimeFile([string]$dir) {
    foreach ($fn in @('electric_tools.lsp', 'electric_tools.fas', 'electric_tools.vlx')) {
        $p = Join-Path $dir $fn
        if (Test-Path -LiteralPath $p) { return $p }
    }
    return $null
}

$runFile = Find-RuntimeFile $elecDir
if (-not $runFile -and (Test-Path -LiteralPath 'C:\ELECTRIC_TOOLS')) {
    $tryC = Find-RuntimeFile 'C:\ELECTRIC_TOOLS'
    if ($tryC) { $elecDir = 'C:\ELECTRIC_TOOLS'; $runFile = $tryC }
}

$iconDir = Join-Path $elecDir 'icon'
if (-not (Test-Path -LiteralPath $iconDir) -and (Test-Path -LiteralPath (Join-Path $elecDir 'icons'))) {
    $iconDir = Join-Path $elecDir 'icons'
}

$cuixFile = $null
foreach ($c in @((Join-Path $elecDir 'ELECTRIC_TOOLS.cuix'), (Join-Path $elecDir 'menu\ELECTRIC_TOOLS.cuix'))) {
    if (Test-Path -LiteralPath $c) { $cuixFile = $c; break }
}

Write-Host "============================================================================"
Write-Host "    CAI DAT TU DONG ELECTRIC TOOLS PRO CHO MOI PHIEN BAN AUTOCAD"
Write-Host "============================================================================"
Write-Host "  Thu muc goc   : $elecDir"
Write-Host "  File chay nhe : $(if ($runFile) { $runFile } else { '[KHONG TIM THAY electric_tools.lsp]' })"
Write-Host "  Thu muc icon  : $iconDir"
Write-Host "  File CUIX     : $(if ($cuixFile) { $cuixFile } else { '[Khong co - se dung .mnu]' })"
Write-Host ""

if (-not $runFile) {
    Write-Host "[LOI] Khong tim thay file electric_tools.lsp trong: $elecDir" -ForegroundColor Red
    Write-Host "      Hay dat CAI_DAT_AUTOCAD.bat cung thu muc voi electric_tools.lsp!"
    return
}

if (Get-Process -Name 'acad' -ErrorAction SilentlyContinue) {
    Write-Host "[CANH BAO] AutoCAD dang mo! Nen DONG AutoCAD truoc khi cai de tranh ghi de Registry." -ForegroundColor Yellow
    Read-Host "           Hay dong AutoCAD roi nhan Enter de tiep tuc (hoac Ctrl+C de huy)"
    Write-Host ""
}

# 2. Luu Registry rieng, dat lai co MenuInstalled (de lan mo dau gan menu 1 lan) & giai nen icon
Write-Host "[1/4] Luu duong dan & kiem tra thu muc icon..."
try {
    New-Item -Path 'HKCU:\Software\BillElectricTools' -Force | Out-Null
    Set-ItemProperty -Path 'HKCU:\Software\BillElectricTools' -Name 'RootPath' -Value $elecDir
    Remove-ItemProperty -Path 'HKCU:\Software\BillElectricTools' -Name 'MenuInstalled' -ErrorAction SilentlyContinue
    Set-ItemProperty -Path 'HKCU:\Environment' -Name 'ELECTRIC_TOOLS_DIR' -Value $elecDir
    if (-not (Test-Path -LiteralPath $iconDir)) {
        New-Item -ItemType Directory -Path $iconDir -Force | Out-Null
    }
    $pngs = @(Get-ChildItem -LiteralPath $iconDir -Filter '*.png' -File -ErrorAction SilentlyContinue)
    if ($pngs.Count -eq 0 -and $cuixFile) {
        Add-Type -AssemblyName System.IO.Compression.FileSystem
        $zip = [System.IO.Compression.ZipFile]::OpenRead($cuixFile)
        $extracted = 0
        foreach ($entry in $zip.Entries) {
            if ($entry.Name -like '*.png') {
                $dest = Join-Path $iconDir $entry.Name
                [System.IO.Compression.ZipFileExtensions]::ExtractToFile($entry, $dest, $true)
                $extracted++
            }
        }
        $zip.Dispose()
        Write-Host "      [OK] Da giai nen $extracted icon PNG vao: $iconDir"
    } else {
        Write-Host "      [OK] Thu muc icon san sang ($($pngs.Count) file .png)."
    }
} catch {
    Write-Host "      [CANH BAO] Buoc 1: $($_.Exception.Message)" -ForegroundColor Yellow
}

# 3. Tao cau noi .bundle chuan Autodesk Autoloader (nap CUIX + chi load file nhe electric_tools.lsp)
Write-Host "[2/4] Tao cau noi .bundle (nap CUIX + file nhe electric_tools.lsp)..."
$appPluginsUser = Join-Path $env:APPDATA 'Autodesk\ApplicationPlugins'
$appPluginsSys  = 'C:\Program Files\Autodesk\ApplicationPlugins'

foreach ($oldB in @(
    (Join-Path $appPluginsUser 'ELECTRIC_TOOLS.bundle'),
    (Join-Path $appPluginsUser 'ELECTRIC_TOOLS_Loader.bundle'),
    (Join-Path $appPluginsSys  'ELECTRIC_TOOLS.bundle'),
    (Join-Path $appPluginsSys  'ELECTRIC_TOOLS_Loader.bundle')
)) {
    if (Test-Path -LiteralPath $oldB) {
        Remove-Item -LiteralPath $oldB -Recurse -Force -ErrorAction SilentlyContinue
    }
}

$bundleDir = Join-Path $appPluginsUser 'ELECTRIC_TOOLS_Loader.bundle'
$contentsDir = Join-Path $bundleDir 'Contents'
New-Item -ItemType Directory -Path $contentsDir -Force | Out-Null

$autoloadLines = @(
    ';;; ELECTRIC TOOLS - AUTOCAD BUNDLE AUTOLOADER (LIGHTWEIGHT PER-DOCUMENT)',
    '(vl-load-com)',
    '(if (not (boundp ''bill:elec-runtime-init))',
    '  (progn',
    '    (setq _bill_f',
    '      (cond',
    '        ((findfile "electric_tools.lsp"))',
    '        ((findfile "electric_tools.fas"))',
    '        ((findfile "electric_tools.vlx"))',
    '        ((and (setq _bill_r (vl-registry-read "HKEY_CURRENT_USER\\Software\\BillElectricTools" "RootPath"))',
    '              (findfile (strcat _bill_r "\\electric_tools.lsp"))))',
    '        ((and _bill_r (findfile (strcat _bill_r "\\electric_tools.fas"))))',
    '        ((and _bill_r (findfile (strcat _bill_r "\\electric_tools.vlx"))))',
    '      )',
    '    )',
    '    (if _bill_f',
    '      (vl-catch-all-apply ''load (list _bill_f))',
    '      (princ "\n[ELECTRIC] Khong tim thay electric_tools.lsp trong Support Path.")',
    '    )',
    '    (setq _bill_f nil _bill_r nil)',
    '  )',
    ')',
    '(princ)'
)
[System.IO.File]::WriteAllText((Join-Path $contentsDir 'elec_autoload.lsp'), (($autoloadLines -join $nl) + $nl), $utf8NoBom)

$cuixEntryXml = ''
if ($cuixFile) {
    Copy-Item -LiteralPath $cuixFile -Destination (Join-Path $contentsDir 'ELECTRIC_TOOLS.cuix') -Force
    $cuixEntryXml = '    <ComponentEntry AppName="ELECTRIC_TOOLS_CUIX" Version="2027.3.0" ModuleName="./Contents/ELECTRIC_TOOLS.cuix" />'
}

$spXml = [System.Security.SecurityElement]::Escape(($elecDir.Replace('\','/') + ';' + $iconDir.Replace('\','/')))
$xmlContent = @(
    '<?xml version="1.0" encoding="utf-8"?>',
    '<ApplicationPackage SchemaVersion="1.0" AutodeskProduct="AutoCAD" ProductType="Application" Name="ELECTRIC TOOLS Loader" AppVersion="2027.3.0" ProductCode="{E4C7A8B1-52F9-4D8E-9A12-7B8C9D0E1F2A}" UpgradeCode="{B2D4F6A8-1357-49AB-8CDE-0123456789AB}">',
    "  <RuntimeRequirements OS=`"Win32|Win64`" Platform=`"AutoCAD*`" SeriesMin=`"R18.0`" SupportPath=`"$spXml`" />",
    '  <Components Description="ELECTRIC TOOLS Native CUIX &amp; Lightweight AutoLISP">',
    '    <RuntimeRequirements OS="Win32|Win64" Platform="AutoCAD*" SeriesMin="R18.0" />',
    $cuixEntryXml,
    '    <ComponentEntry AppName="ELECTRIC_TOOLS_Runtime" Version="2027.3.0" ModuleName="./Contents/elec_autoload.lsp" LoadOnAutoCADStartup="True" PerDocument="True" />',
    '  </Components>',
    '</ApplicationPackage>'
) | Where-Object { $_ -ne '' }

[System.IO.File]::WriteAllText((Join-Path $bundleDir 'PackageContents.xml'), (($xmlContent -join $nl) + $nl), $utf8NoBom)
Write-Host "      [OK] Da tao bundle: $bundleDir"

# 4. Cau hinh Registry cho tat ca phien ban & Profile AutoCAD (Startup Suite -> electric_tools.lsp)
Write-Host "[3/4] Cau hinh Registry (Support Path, TRUSTEDPATHS, Startup Suite -> electric_tools.lsp)..."

function Add-SemiPath([string]$regPath, [string]$valName, [string[]]$items) {
    if (-not (Test-Path -LiteralPath $regPath)) { New-Item -Path $regPath -Force | Out-Null }
    $prop = Get-ItemProperty -LiteralPath $regPath -Name $valName -ErrorAction SilentlyContinue
    $cur = if ($prop -and $null -ne $prop.$valName) { [string]$prop.$valName } else { '' }
    $parts = @($cur -split ';' | Where-Object { -not [string]::IsNullOrWhiteSpace($_) })
    $normSet = @($parts | ForEach-Object { $_.Trim().Replace('/','\').TrimEnd('\').ToLower() })
    $toAdd = @()
    foreach ($it in $items) {
        if (-not [string]::IsNullOrWhiteSpace($it)) {
            $k = $it.Trim().Replace('/','\').TrimEnd('\').ToLower()
            if ($normSet -notcontains $k) { $toAdd += $it; $normSet += $k }
        }
    }
    if ($toAdd.Count -gt 0) {
        Set-ItemProperty -LiteralPath $regPath -Name $valName -Value (($toAdd + $parts) -join ';')
    }
}

function Set-StartupFile([string]$suKey, [string]$targetFile) {
    if (-not (Test-Path -LiteralPath $suKey)) { New-Item -Path $suKey -Force | Out-Null }
    $suReg = Get-Item -LiteralPath $suKey -ErrorAction SilentlyContinue
    $num = 0
    if ($suReg) { [void][int]::TryParse([string]$suReg.GetValue('NumStartup'), [ref]$num) }
    $kept = New-Object System.Collections.ArrayList
    for ($i = 1; $i -le $num; $i++) {
        $v = [string]$suReg.GetValue("${i}Startup")
        if ($v -and -not ($v -match 'startup_electric|electric_tools|elec_loader|elec_autoload')) {
            [void]$kept.Add($v)
        }
        Remove-ItemProperty -LiteralPath $suKey -Name "${i}Startup" -ErrorAction SilentlyContinue
    }
    [void]$kept.Add($targetFile)
    for ($k = 0; $k -lt $kept.Count; $k++) {
        Set-ItemProperty -LiteralPath $suKey -Name "$($k + 1)Startup" -Value $kept[$k]
    }
    Set-ItemProperty -LiteralPath $suKey -Name 'NumStartup' -Value "$($kept.Count)"
}

$acadBase = 'HKCU:\Software\Autodesk\AutoCAD'
$profCount = 0
$menuDir = Join-Path $elecDir 'menu'
$spItems = @($elecDir, $iconDir)
if (Test-Path -LiteralPath $menuDir) { $spItems += $menuDir }
$trustItems = @($elecDir, "$elecDir\...", "$bundleDir\...")

if (Test-Path -LiteralPath $acadBase) {
    foreach ($relKey in @(Get-ChildItem -LiteralPath $acadBase -ErrorAction SilentlyContinue | Where-Object { $_.PSChildName -match '^R[0-9]' })) {
        foreach ($prodKey in @(Get-ChildItem -LiteralPath $relKey.PSPath -ErrorAction SilentlyContinue | Where-Object { $_.PSChildName -like 'ACAD-*' })) {
            $verVars = Join-Path $prodKey.PSPath 'Variables'
            if (-not (Test-Path -LiteralPath $verVars)) { New-Item -Path $verVars -Force | Out-Null }
            Set-ItemProperty -LiteralPath $verVars -Name 'APPAUTOLOAD' -Value 14 -Type DWord -ErrorAction SilentlyContinue

            $profsRoot = Join-Path $prodKey.PSPath 'Profiles'
            if (Test-Path -LiteralPath $profsRoot) {
                foreach ($profKey in @(Get-ChildItem -LiteralPath $profsRoot -ErrorAction SilentlyContinue)) {
                    $profCount++
                    $pGen = Join-Path $profKey.PSPath 'General'
                    $pVar = Join-Path $profKey.PSPath 'Variables'
                    $pSu  = Join-Path $profKey.PSPath 'Dialogs\Appload\Startup'

                    Add-SemiPath $pGen 'ACAD' $spItems
                    Add-SemiPath $pVar 'TRUSTEDPATHS' $trustItems
                    if (-not (Test-Path -LiteralPath $pVar)) { New-Item -Path $pVar -Force | Out-Null }
                    Set-ItemProperty -LiteralPath $pVar -Name 'ACADLSPASDOC' -Value 1 -Type DWord -ErrorAction SilentlyContinue
                    Set-StartupFile $pSu $runFile
                    Write-Host "      [OK] $($relKey.PSChildName)\$($prodKey.PSChildName) -> Profile: $($profKey.PSChildName)"
                }
            }
        }
    }
}

Write-Host "[4/4] Hoan tat!"
Write-Host ""
Write-Host "============================================================================"
Write-Host "  [HOAN TAT] Da cai dat ELECTRIC TOOLS PRO cho AutoCAD ($profCount Profile)!"
Write-Host "  - Lan mo dau tien se tu dong gan Menu/Toolbar 1 lan duy nhat."
Write-Host "  - Tu lan mo sau, AutoCAD chi load file nhe electric_tools.lsp."
Write-Host "============================================================================"
