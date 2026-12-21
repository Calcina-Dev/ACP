# PowerShell helper to download OneDrive shared Excel file
param(
    [string]$Url = "https://1drv.ms/x/c/4f15292e096846ac/IQDAEAynv_YnQKz_lzkK1kqMAfF9K8lv15zZIiGvWQ4KkqY?e=E67uFw",
    [string]$OutFile = "d:\ACP\conteo\PROGRAMACIONES_SEMANA_ACTUAL.xlsx"
)

try {
    Add-Type -AssemblyName System.Net.Http
    $handler = New-Object System.Net.Http.HttpClientHandler
    $handler.CookieContainer = New-Object System.Net.CookieContainer
    $handler.AllowAutoRedirect = $true
    $client = New-Object System.Net.Http.HttpClient($handler)
    $client.DefaultRequestHeaders.Add("User-Agent", "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36")

    # 1. First request to establish session and cookies
    $res1 = $client.GetAsync($Url).Result
    
    # 2. Extract direct download or download.aspx
    $downloadUrl = "https://onedrive.live.com/personal/4f15292e096846ac/_layouts/15/download.aspx?UniqueId=a70c10c0-f6bf-4027-acff-97390ad64a8c"
    
    $bytes = $client.GetByteArrayAsync($downloadUrl).Result
    if ($bytes.Length -gt 50000) {
        [System.IO.File]::WriteAllBytes($OutFile, $bytes)
        Write-Output "SUCCESS: Downloaded $($bytes.Length) bytes to $OutFile"
        exit 0
    } else {
        Write-Error "Downloaded file too small: $($bytes.Length) bytes"
        exit 1
    }
} catch {
    Write-Error "Error downloading OneDrive file: $_"
    exit 1
}
