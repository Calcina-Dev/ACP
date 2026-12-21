$ErrorActionPreference = "Continue"

$scriptR   = "D:\ACP\Actualizacion data maestra\actualizar_data_maestra.R"
$rscript   = Join-Path $env:LOCALAPPDATA "Programs\R\R-4.6.1\bin\Rscript.exe"
if (-not (Test-Path $rscript)) {
    $found = Get-ChildItem -Path "$env:LOCALAPPDATA\Programs\R", "C:\Program Files\R" -Recurse -Filter "Rscript.exe" -ErrorAction SilentlyContinue | Select-Object -First 1 -ExpandProperty FullName
    if ($found) { $rscript = $found }
}

function Resolve-AcpArandanoRoot {
    $sub = "Proyecciones Agrícolas ACP - General\3.- Arándano"
    $cands = @()
    if ($env:ACP_ARANDANO_ROOT)  { $cands += $env:ACP_ARANDANO_ROOT }
    if ($env:OneDriveCommercial) { $cands += (Join-Path $env:OneDriveCommercial $sub) }
    if ($env:OneDrive)           { $cands += (Join-Path $env:OneDrive $sub) }
    if ($env:USERPROFILE) {
        $cands += (Join-Path $env:USERPROFILE "OneDrive - AGRICOLA CERRO PRIETO S.A\$sub")
        $cands += (Join-Path $env:USERPROFILE "AGRICOLA CERRO PRIETO S.A\$sub")
        Get-ChildItem -Path $env:USERPROFILE -Directory -Filter "OneDrive*" -ErrorAction SilentlyContinue | ForEach-Object {
            $cands += (Join-Path $_.FullName $sub)
        }
    }
    foreach ($p in ($cands | Select-Object -Unique)) {
        if ($p -and (Test-Path $p)) { return $p }
    }
    return ($cands | Select-Object -First 1)
}

$logDir      = "D:\ACP\Actualizacion data maestra\logs"
$logFile     = Join-Path $logDir "cron_data_maestra.log"
$statusLocal = "D:\ACP\Actualizacion data maestra\cron_status.json"
$acpRoot     = Resolve-AcpArandanoRoot
$statusDrive = if ($acpRoot) { Join-Path $acpRoot "Proyectos R\estado_apps\CRON_data_maestra_status.json" } else { "" }

if (-not (Test-Path $logDir)) { New-Item -ItemType Directory -Path $logDir -Force | Out-Null }

function Write-CronStatus($estado, $inicioStr, $finStr, $durSeg, $exitCode, $msg) {
    $obj = [ordered]@{
        ultima_corrida = $finStr
        inicio         = $inicioStr
        estado         = $estado
        duracion_seg   = [math]::Round($durSeg, 1)
        exit_code      = $exitCode
        horario        = "07:30-17:30 (c/30m)"
        mensaje        = $msg
    }
    $json = $obj | ConvertTo-Json -Depth 3
    try { Set-Content -Path $statusLocal -Value $json -Encoding UTF8 } catch {}
    try {
        $dDir = Split-Path -Parent $statusDrive
        if (Test-Path $dDir) { Set-Content -Path $statusDrive -Value $json -Encoding UTF8 }
    } catch {}
}

$t0 = Get-Date
$inicioStr = $t0.ToString("dd/MM/yyyy HH:mm:ss")
Write-CronStatus "EN_CURSO" $inicioStr $inicioStr 0 0 "Ejecutando actualizar_data_maestra.R..."

Add-Content -Path $logFile -Value ("`n[" + $inicioStr + "] === INICIO CRON DATA MAESTRA ===")
$out = & $rscript $scriptR 2>&1
$code = $LASTEXITCODE
$t1 = Get-Date
$finStr = $t1.ToString("dd/MM/yyyy HH:mm:ss")
$dur = ($t1 - $t0).TotalSeconds

$tailLines = ($out | Select-Object -Last 8) -join "`n"
Add-Content -Path $logFile -Value $tailLines
Add-Content -Path $logFile -Value ("[" + $finStr + "] === FIN (exit=" + $code + ", " + [math]::Round($dur, 1) + "s) ===")

if ($code -eq 0) {
    Write-CronStatus "OK" $inicioStr $finStr $dur $code "Actualización completada correctamente"
} else {
    Write-CronStatus "ERROR" $inicioStr $finStr $dur $code ("Error en Rscript (código " + $code + ")")
}
