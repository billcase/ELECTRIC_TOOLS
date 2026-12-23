@echo off
chcp 65001 >nul
title CAI DAT & KHOI DONG TU DONG ELECTRIC TOOLS PRO FOR ZWCAD - NGOCBACH@GMAIL.COM
set "BAT_SELF=%~f0"
set "BAT_DIR=%~dp0"
powershell -NoProfile -ExecutionPolicy Bypass -Command "$l = Get-Content -LiteralPath $env:BAT_SELF -Encoding UTF8; $i = [Array]::IndexOf($l, ('#__PS_' + 'BEGIN__')); & ([scriptblock]::Create(($l[($i+1)..($l.Count-1)] -join [Environment]::NewLine)))"
echo.
pause
exit /b
#__PS_BEGIN__
$ErrorActionPreference = 'Continue'
$nl = [Environment]::NewLine
$ansi = [System.Text.Encoding]::Default

# 1. Xac dinh thu muc goc & file runtime nhe (electric_tools.lsp)
$elecDir = $env:BAT_DIR.TrimEnd('\', '/')
function Find-ZwRuntime([string]$dir) {
    foreach ($fn in @('electric_tools.lsp', 'electric_tools.zelx', 'electric_tools.fas')) {
        $p = Join-Path $dir $fn
        if (Test-Path -LiteralPath $p) { return $p }
    }
    return $null
}

$runFile = Find-ZwRuntime $elecDir
if (-not $runFile -and (Test-Path -LiteralPath 'C:\ELECTRIC_TOOLS')) {
    $tryC = Find-ZwRuntime 'C:\ELECTRIC_TOOLS'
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
Write-Host "      DANG DANG KY AUTO-LOAD BO LISP ELECTRIC TOOLS PRO VAO ZWCAD"
Write-Host "============================================================================"
Write-Host "  Thu muc goc  : $elecDir"
Write-Host "  File chay nhe: $(if ($runFile) { $runFile } else { '[KHONG TIM THAY electric_tools.lsp]' })"
Write-Host "  Thu muc icon : $iconDir"
Write-Host ""

if (-not $runFile) {
    Write-Host "[LOI] Khong tim thay file electric_tools.lsp trong: $elecDir" -ForegroundColor Red
    Write-Host "      Hay dat CAI_DAT_ZWCAD.bat cung thu muc voi electric_tools.lsp!"
    return
}

$zwRunning = [bool](Get-Process -Name 'ZWCAD' -ErrorAction SilentlyContinue)
if ($zwRunning) {
    Write-Host "[CANH BAO] ZWCAD dang mo! Nen DONG ZWCAD truoc de luu Registry on dinh." -ForegroundColor Yellow
    Read-Host "           Hay dong ZWCAD roi nhan Enter de tiep tuc (hoac Ctrl+C de huy)"
    $zwRunning = [bool](Get-Process -Name 'ZWCAD' -ErrorAction SilentlyContinue)
    Write-Host ""
}

# 2. Luu Registry rieng, xoa co MenuInstalled (de lan mo dau nap menu 1 lan) & giai nen icon
Write-Host "[1/4] Luu duong dan & kiem tra thu muc icon..."
foreach ($rk in @('HKCU:\Software\BillElectricTools_ZW', 'HKCU:\Software\BillElectricTools')) {
    New-Item -Path $rk -Force | Out-Null
    Set-ItemProperty -Path $rk -Name 'RootPath' -Value $elecDir
}
Remove-ItemProperty -Path 'HKCU:\Software\BillElectricTools_ZW' -Name 'MenuInstalled' -ErrorAction SilentlyContinue
Set-ItemProperty -Path 'HKCU:\Environment' -Name 'ELECTRIC_TOOLS_DIR' -Value $elecDir

if (-not (Test-Path -LiteralPath $iconDir)) { New-Item -ItemType Directory -Path $iconDir -Force | Out-Null }
$pngs = @(Get-ChildItem -LiteralPath $iconDir -Filter '*.png' -File -ErrorAction SilentlyContinue)
if ($pngs.Count -eq 0 -and $cuixFile) {
    try {
        Add-Type -AssemblyName System.IO.Compression.FileSystem
        $zip = [System.IO.Compression.ZipFile]::OpenRead($cuixFile)
        $extracted = 0
        foreach ($entry in $zip.Entries) {
            if ($entry.Name -like '*.png') {
                [System.IO.Compression.ZipFileExtensions]::ExtractToFile($entry, (Join-Path $iconDir $entry.Name), $true)
                $extracted++
            }
        }
        $zip.Dispose()
        Write-Host "      [OK] Da giai nen $extracted icon PNG vao: $iconDir"
    } catch {
        Write-Host "      [CANH BAO] Loi giai nen icon: $($_.Exception.Message)" -ForegroundColor Yellow
    }
} else {
    Write-Host "      [OK] Thu muc icon san sang ($($pngs.Count) file .png)."
}

# 3. Cap nhat Registry Support Path, SECURELOAD & Startup Suite (-> electric_tools.lsp)
Write-Host "[2/4] Cap nhat Registry Support Path, SECURELOAD & Startup Suite (-> electric_tools.lsp)..."
$menuDir = Join-Path $elecDir 'menu'
$addDirs = @($elecDir, $iconDir)
if (Test-Path -LiteralPath $menuDir) { $addDirs += $menuDir }

function Add-ZwSemiPath([string]$regPath, [string]$valName, [string[]]$items) {
    $prop = Get-ItemProperty -LiteralPath $regPath -Name $valName -ErrorAction SilentlyContinue
    if ($null -eq $prop -or $null -eq $prop.$valName) { return $false }
    $cur = [string]$prop.$valName
    $parts = @($cur -split ';' | Where-Object { -not [string]::IsNullOrWhiteSpace($_) })
    $normSet = @($parts | ForEach-Object { $_.Trim().Replace('/','\').TrimEnd('\').ToLower() })
    $toAdd = @()
    foreach ($it in $items) {
        $k = $it.Trim().Replace('/','\').TrimEnd('\').ToLower()
        if ($normSet -notcontains $k) { $toAdd += $it; $normSet += $k }
    }
    if ($toAdd.Count -gt 0) {
        Set-ItemProperty -LiteralPath $regPath -Name $valName -Value (($parts + $toAdd) -join ';')
        return $true
    }
    return $false
}

function Set-ZwStartupFile([string]$suKey, [string]$targetFile) {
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

$zwBase = 'HKCU:\Software\ZWSOFT\ZWCAD'
$spHitDirs = New-Object System.Collections.ArrayList
$spCount = 0; $varCount = 0; $suCount = 0

if (Test-Path -LiteralPath $zwBase) {
    $allKeys = @(Get-ChildItem -LiteralPath $zwBase -Recurse -ErrorAction SilentlyContinue)
    foreach ($k in $allKeys) {
        $nm = $k.PSChildName; $p = $k.PSPath
        if ($nm -eq 'Config' -or $nm -eq 'General') {
            foreach ($vn in @('ZWCAD', 'ACAD', 'SupportPath')) {
                $pr = Get-ItemProperty -LiteralPath $p -Name $vn -ErrorAction SilentlyContinue
                if ($pr -and $pr.$vn) {
                    if (Add-ZwSemiPath $p $vn $addDirs) { $spCount++ }
                    foreach ($seg in ([string]$pr.$vn -split ';')) {
                        $d = $seg.Trim()
                        if ($d -and (Test-Path -LiteralPath (Join-Path $d 'zwcaddoc.lsp'))) { [void]$spHitDirs.Add($d) }
                    }
                }
            }
        } elseif ($nm -eq 'Variables') {
            Set-ItemProperty -LiteralPath $p -Name 'SECURELOAD' -Value '0' -ErrorAction SilentlyContinue
            $varCount++
        } elseif ($nm -eq 'Profiles') {
            foreach ($profKey in @(Get-ChildItem -LiteralPath $p -ErrorAction SilentlyContinue)) {
                Set-ZwStartupFile (Join-Path $profKey.PSPath 'Dialogs\Appload\Startup') $runFile
                $suCount++
            }
        }
    }
    Write-Host "      [OK] Support Path: $spCount nhanh | SECURELOAD: $varCount nhanh | Startup Suite: $suCount Profile."
} else {
    Write-Host "      [CANH BAO] Khong tim thay nhanh HKCU\Software\ZWSOFT\ZWCAD trong Registry!" -ForegroundColor Yellow
}

# 4. Ghep khoi tu dong nap electric_tools.lsp vao MOI zwcaddoc.lsp (khong de len HVAC23 / Lisp khac)
Write-Host "[3/4] Ghep khoi nap nhe electric_tools.lsp vao zwcaddoc.lsp..."
$elecLisp = $elecDir.Replace('\', '/').TrimEnd('/') + '/'

$blockLines = @(
    ';; [ELECTRIC_TOOLS_BEGIN]',
    '(vl-load-com)',
    '(if (not (boundp ''bill:elec-runtime-init))',
    '  (progn',
    '    (vl-catch-all-apply ''setvar (list "SECURELOAD" 0))',
    "    (setq e_env_var `"$elecLisp`")",
    '    (setq _zw_ef',
    '      (cond',
    '        ((findfile "electric_tools.lsp"))',
    '        ((findfile "electric_tools.zelx"))',
    '        ((findfile "electric_tools.fas"))',
    "        ((vl-file-systime `"${elecLisp}electric_tools.lsp`") `"${elecLisp}electric_tools.lsp`")",
    "        ((vl-file-systime `"${elecLisp}electric_tools.zelx`") `"${elecLisp}electric_tools.zelx`")",
    "        ((vl-file-systime `"${elecLisp}electric_tools.fas`") `"${elecLisp}electric_tools.fas`")",
    '      )',
    '    )',
    '    (if _zw_ef (vl-catch-all-apply ''load (list _zw_ef)))',
    '    (setq _zw_ef nil)',
    '  )',
    ')',
    '(princ)',
    ';; [ELECTRIC_TOOLS_END]'
)
$blockText = ($blockLines -join $nl) + $nl
[System.IO.File]::WriteAllText((Join-Path $elecDir 'zwcaddoc_electric.lsp'), $blockText, $ansi)

$targets = New-Object System.Collections.ArrayList
$appZw = Join-Path $env:APPDATA 'ZWSOFT\ZWCAD'
if (Test-Path -LiteralPath $appZw) {
    foreach ($sd in @(Get-ChildItem -LiteralPath $appZw -Directory -Recurse -ErrorAction SilentlyContinue | Where-Object { $_.Name -like '*Support*' })) {
        [void]$targets.Add($sd.FullName)
    }
}
foreach ($hd in $spHitDirs) { [void]$targets.Add($hd) }
[void]$targets.Add($elecDir)

$uniqTargets = @($targets | ForEach-Object { $_.TrimEnd('\') } | Select-Object -Unique)
foreach ($dir in $uniqTargets) {
    $zwdoc = Join-Path $dir 'zwcaddoc.lsp'
    if (Test-Path -LiteralPath $zwdoc) {
        $old = [System.IO.File]::ReadAllText($zwdoc, $ansi)
        $old = [regex]::Replace($old, '(?s)\r?\n?;; \[ELECTRIC_TOOLS_BEGIN\].*?;; \[ELECTRIC_TOOLS_END\]\r?\n?', '').TrimEnd()
        $new = if ($old -ne '') { $old + $nl + $nl + $blockText } else { $blockText }
    } else {
        $new = $blockText
    }
    [System.IO.File]::WriteAllText($zwdoc, $new, $ansi)
    Write-Host "      [OK] $zwdoc"
}

# 5. Tim ZWCAD.exe va khoi dong
Write-Host "[4/4] Hoan tat!"
Write-Host ""
$zwExe = $null
foreach ($pf in @('C:\Program Files\ZWSOFT', 'C:\Program Files (x86)\ZWSOFT')) {
    if (-not $zwExe -and (Test-Path -LiteralPath $pf)) {
        $found = Get-ChildItem -LiteralPath $pf -Filter 'ZWCAD.exe' -Recurse -File -ErrorAction SilentlyContinue | Sort-Object FullName -Descending | Select-Object -First 1
        if ($found) { $zwExe = $found.FullName }
    }
}

if ($zwRunning) {
    Write-Host "[THONG BAO] ZWCAD hien dang mo. Hay DONG va MO LAI ZWCAD!" -ForegroundColor Yellow
} elseif ($zwExe) {
    Write-Host "Dang khoi dong ZWCAD: $zwExe"
    Start-Process -FilePath $zwExe
} else {
    Write-Host "[HOAN TAT] Cau hinh da luu xong. Hay mo ZWCAD tu Desktop!"
}
