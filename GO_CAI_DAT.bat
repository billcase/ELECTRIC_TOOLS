@echo off
chcp 65001 >nul
title GO CAI DAT ELECTRIC TOOLS PRO - AUTOCAD & ZWCAD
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

$curDir = $env:BAT_DIR.TrimEnd('\', '/')
$regRoot1 = (Get-ItemProperty -Path 'HKCU:\Software\BillElectricTools' -Name 'RootPath' -ErrorAction SilentlyContinue).RootPath
$regRoot2 = (Get-ItemProperty -Path 'HKCU:\Software\BillElectricTools_ZW' -Name 'RootPath' -ErrorAction SilentlyContinue).RootPath
$elecDir = if ($regRoot1) { $regRoot1.TrimEnd('\','/') } elseif ($regRoot2) { $regRoot2.TrimEnd('\','/') } else { $curDir }

$roots = @($elecDir, $curDir, 'C:\ELECTRIC_TOOLS') | Where-Object { $_ } | ForEach-Object { $_.TrimEnd('\','/').ToLower() } | Select-Object -Unique

function Is-ElecPath([string]$item) {
    if ([string]::IsNullOrWhiteSpace($item)) { return $false }
    $n = $item.Trim().Replace('/','\').TrimEnd('\').ToLower()
    if ($n -like '*\electric_tools*' -or $n -like '*electric_tools_loader.bundle*') { return $true }
    foreach ($r in $roots) {
        if ($n -eq $r -or $n.StartsWith($r + '\')) { return $true }
    }
    return $false
}

function Clean-SemiList([string]$regPath, [string]$valName) {
    $prop = Get-ItemProperty -LiteralPath $regPath -Name $valName -ErrorAction SilentlyContinue
    if ($null -eq $prop -or $null -eq $prop.$valName) { return $false }
    $raw = [string]$prop.$valName
    if ([string]::IsNullOrEmpty($raw)) { return $false }
    $parts = $raw -split ';'
    $kept = @($parts | Where-Object { -not (Is-ElecPath $_) })
    if ($kept.Count -ne $parts.Count) {
        Set-ItemProperty -LiteralPath $regPath -Name $valName -Value ($kept -join ';')
        return $true
    }
    return $false
}

function Clean-StartupSuite([string]$suKey) {
    if (-not (Test-Path -LiteralPath $suKey)) { return $false }
    $item = Get-Item -LiteralPath $suKey -ErrorAction SilentlyContinue
    if (-not $item) { return $false }
    $num = 0
    [void][int]::TryParse([string]$item.GetValue('NumStartup'), [ref]$num)
    if ($num -le 0) { return $false }
    $kept = New-Object System.Collections.ArrayList
    $removed = $false
    for ($i = 1; $i -le $num; $i++) {
        $v = [string]$item.GetValue("${i}Startup")
        if ($v -and ($v -match 'electric_tools|startup_electric|elec_loader|elec_autoload')) { $removed = $true }
        elseif ($v) { [void]$kept.Add($v) }
    }
    if ($removed) {
        for ($i = 1; $i -le $num; $i++) { Remove-ItemProperty -LiteralPath $suKey -Name "${i}Startup" -ErrorAction SilentlyContinue }
        for ($k = 0; $k -lt $kept.Count; $k++) { Set-ItemProperty -LiteralPath $suKey -Name "$($k + 1)Startup" -Value $kept[$k] }
        Set-ItemProperty -LiteralPath $suKey -Name 'NumStartup' -Value "$($kept.Count)"
        return $true
    }
    return $false
}

Write-Host "============================================================================"
Write-Host "         GO CAI DAT BO LISP ELECTRIC TOOLS PRO (AUTOCAD & ZWCAD)"
Write-Host "============================================================================"
Write-Host "  Thu muc bo Lisp : $elecDir"
Write-Host "  (Thu muc code & Block .dwg tren o cung KHONG bi xoa.)"
Write-Host ""

if ((Get-Process -Name 'acad' -ErrorAction SilentlyContinue) -or (Get-Process -Name 'ZWCAD' -ErrorAction SilentlyContinue)) {
    Write-Host "[CANH BAO] AutoCAD hoac ZWCAD dang mo! Nen DONG CAD truoc khi go." -ForegroundColor Yellow
    Write-Host ""
}

Write-Host "Chon pham vi go cai dat:"
Write-Host "  [1] Go sach cho CA AutoCAD va ZWCAD (Khuyen dung)"
Write-Host "  [2] Chi go cho AutoCAD"
Write-Host "  [3] Chi go cho ZWCAD"
Write-Host "  [0] Thoat"
Write-Host ""
$choice = Read-Host "Nhap lua chon (1/2/3/0) [Mac dinh = 1]"
if ([string]::IsNullOrWhiteSpace($choice)) { $choice = '1' }
if ($choice -eq '0') { return }

$doAcad = ($choice -eq '1' -or $choice -eq '2')
$doZw   = ($choice -eq '1' -or $choice -eq '3')
if (-not $doAcad -and -not $doZw) { Write-Host "Lua chon khong hop le."; return }
Write-Host ""

if ($doAcad) {
    Write-Host "[AUTOCAD] Go cau noi .bundle..."
    foreach ($b in @(
        (Join-Path $env:APPDATA 'Autodesk\ApplicationPlugins\ELECTRIC_TOOLS_Loader.bundle'),
        (Join-Path $env:APPDATA 'Autodesk\ApplicationPlugins\ELECTRIC_TOOLS.bundle'),
        'C:\Program Files\Autodesk\ApplicationPlugins\ELECTRIC_TOOLS_Loader.bundle',
        'C:\Program Files\Autodesk\ApplicationPlugins\ELECTRIC_TOOLS.bundle'
    )) {
        if (Test-Path -LiteralPath $b) {
            Remove-Item -LiteralPath $b -Recurse -Force -ErrorAction SilentlyContinue
            if (Test-Path -LiteralPath $b) {
                Write-Host "      [CANH BAO] Khong xoa duoc $b (hay chay Run as Administrator)" -ForegroundColor Yellow
            } else {
                Write-Host "      [OK] Da xoa: $b"
            }
        }
    }

    Write-Host "[AUTOCAD] Don Registry (Startup Suite, Support Path, TRUSTEDPATHS)..."
    $base = 'HKCU:\Software\Autodesk\AutoCAD'
    $pCnt = 0; $suCnt = 0; $spCnt = 0
    if (Test-Path -LiteralPath $base) {
        foreach ($rel in @(Get-ChildItem -LiteralPath $base -ErrorAction SilentlyContinue | Where-Object { $_.PSChildName -match '^R[0-9]' })) {
            foreach ($prod in @(Get-ChildItem -LiteralPath $rel.PSPath -ErrorAction SilentlyContinue | Where-Object { $_.PSChildName -like 'ACAD-*' })) {
                $prRoot = Join-Path $prod.PSPath 'Profiles'
                if (Test-Path -LiteralPath $prRoot) {
                    foreach ($prof in @(Get-ChildItem -LiteralPath $prRoot -ErrorAction SilentlyContinue)) {
                        $pCnt++
                        if (Clean-SemiList (Join-Path $prof.PSPath 'General') 'ACAD') { $spCnt++ }
                        if (Clean-SemiList (Join-Path $prof.PSPath 'Variables') 'TRUSTEDPATHS') { $spCnt++ }
                        if (Clean-StartupSuite (Join-Path $prof.PSPath 'Dialogs\Appload\Startup')) { $suCnt++ }
                    }
                }
            }
        }
        Write-Host "      [OK] Da quet $pCnt Profile | Go Startup Suite: $suCnt | Don Path: $spCnt"
    }
    Write-Host ""
}

if ($doZw) {
    Write-Host "[ZWCAD] Go khoi ELECTRIC_TOOLS khoi zwcaddoc.lsp (giu nguyen Lisp khac)..."
    $targets = New-Object System.Collections.ArrayList
    $appZw = Join-Path $env:APPDATA 'ZWSOFT\ZWCAD'
    if (Test-Path -LiteralPath $appZw) {
        foreach ($sd in @(Get-ChildItem -LiteralPath $appZw -Directory -Recurse -ErrorAction SilentlyContinue | Where-Object { $_.Name -like '*Support*' })) {
            [void]$targets.Add($sd.FullName)
        }
    }
    $zwBase = 'HKCU:\Software\ZWSOFT\ZWCAD'
    $spCnt = 0; $suCnt = 0
    if (Test-Path -LiteralPath $zwBase) {
        foreach ($k in @(Get-ChildItem -LiteralPath $zwBase -Recurse -ErrorAction SilentlyContinue)) {
            $nm = $k.PSChildName; $p = $k.PSPath
            if ($nm -eq 'Config' -or $nm -eq 'General') {
                foreach ($vn in @('ZWCAD','ACAD','SupportPath')) {
                    $pr = Get-ItemProperty -LiteralPath $p -Name $vn -ErrorAction SilentlyContinue
                    if ($pr -and $pr.$vn) {
                        foreach ($d in ([string]$pr.$vn -split ';')) { if ($d.Trim()) { [void]$targets.Add($d.Trim()) } }
                        if (Clean-SemiList $p $vn) { $spCnt++ }
                    }
                }
            } elseif ($nm -eq 'Profiles') {
                foreach ($prof in @(Get-ChildItem -LiteralPath $p -ErrorAction SilentlyContinue)) {
                    if (Clean-StartupSuite (Join-Path $prof.PSPath 'Dialogs\Appload\Startup')) { $suCnt++ }
                }
            }
        }
    }
    foreach ($d in @($elecDir, $curDir)) { if ($d -and (Test-Path -LiteralPath $d)) { [void]$targets.Add($d) } }
    $uniq = @($targets | ForEach-Object { $_.TrimEnd('\') } | Select-Object -Unique)
    $docCnt = 0
    foreach ($dir in $uniq) {
        $zwdoc = Join-Path $dir 'zwcaddoc.lsp'
        if (Test-Path -LiteralPath $zwdoc) {
            $old = [System.IO.File]::ReadAllText($zwdoc, $ansi)
            if ($old -match ';; \[ELECTRIC_TOOLS_BEGIN\]') {
                $clean = [regex]::Replace($old, '(?s)\r?\n?;; \[ELECTRIC_TOOLS_BEGIN\].*?;; \[ELECTRIC_TOOLS_END\]\r?\n?', '').Trim()
                if ([string]::IsNullOrWhiteSpace($clean)) {
                    Remove-Item -LiteralPath $zwdoc -Force -ErrorAction SilentlyContinue
                    Write-Host "      [OK] Da xoa (file trong): $zwdoc"
                } else {
                    [System.IO.File]::WriteAllText($zwdoc, ($clean + $nl), $ansi)
                    Write-Host "      [OK] Da go khoi ELECTRIC_TOOLS khoi: $zwdoc"
                }
                $docCnt++
            }
        }
    }
    $tmpZw = Join-Path $elecDir 'zwcaddoc_electric.lsp'
    if (Test-Path -LiteralPath $tmpZw) { Remove-Item -LiteralPath $tmpZw -Force -ErrorAction SilentlyContinue }
    Write-Host "      [OK] Don zwcaddoc.lsp: $docCnt file | Support Path: $spCnt nhanh | Startup Suite: $suCnt Profile."
    Write-Host ""
}

if ($doAcad -and $doZw) {
    Remove-Item -Path 'HKCU:\Software\BillElectricTools' -Recurse -Force -ErrorAction SilentlyContinue
    Remove-Item -Path 'HKCU:\Software\BillElectricTools_ZW' -Recurse -Force -ErrorAction SilentlyContinue
    Remove-ItemProperty -Path 'HKCU:\Environment' -Name 'ELECTRIC_TOOLS_DIR' -ErrorAction SilentlyContinue
    Write-Host "[WINDOWS] Da xoa khoa Registry & bien moi truong rieng cua ELECTRIC TOOLS."
    Write-Host ""
}

Write-Host "============================================================================"
Write-Host "  [HOAN TAT] Da go cai dat ELECTRIC TOOLS PRO!"
Write-Host "  - Cac bo Lisp khac (HVAC15 / HVAC23) duoc giu nguyen ven."
Write-Host "  - Neu mo CAD van con thay Menu cu: go MENUUNLOAD -> ELECTRIC_TOOLS -> Unload."
Write-Host "============================================================================"
