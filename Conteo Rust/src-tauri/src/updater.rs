use anyhow::{anyhow, Context, Result};
use serde::{Deserialize, Serialize};
use std::fs;
use std::path::PathBuf;
use std::process::Command;

pub const DEFAULT_GITHUB_REPO: &str = "Calcina-Dev/ACP";

#[derive(Debug, Clone, Serialize)]
pub struct UpdateCheckInfo {
    pub has_update: bool,
    pub current_version: String,
    pub latest_version: String,
    pub release_name: String,
    pub release_notes: String,
    pub download_url: String,
    pub asset_name: String,
    pub html_url: String,
}

#[derive(Debug, Deserialize)]
struct GhRelease {
    tag_name: Option<String>,
    name: Option<String>,
    body: Option<String>,
    html_url: Option<String>,
    assets: Option<Vec<GhAsset>>,
}

#[derive(Debug, Deserialize)]
struct GhAsset {
    name: String,
    browser_download_url: String,
}

fn parse_semver(s: &str) -> (u32, u32, u32) {
    let clean = s.trim().trim_start_matches(['v', 'V']);
    let mut parts = clean.split('.');
    let major = parts
        .next()
        .and_then(|x| x.chars().take_while(|c| c.is_ascii_digit()).collect::<String>().parse().ok())
        .unwrap_or(0);
    let minor = parts
        .next()
        .and_then(|x| x.chars().take_while(|c| c.is_ascii_digit()).collect::<String>().parse().ok())
        .unwrap_or(0);
    let patch = parts
        .next()
        .and_then(|x| x.chars().take_while(|c| c.is_ascii_digit()).collect::<String>().parse().ok())
        .unwrap_or(0);
    (major, minor, patch)
}

pub fn check_latest_github_release(repo: Option<&str>) -> Result<UpdateCheckInfo> {
    let repo_slug = repo
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .unwrap_or(DEFAULT_GITHUB_REPO);
    let current_ver = env!("CARGO_PKG_VERSION").to_string();
    let url = format!("https://api.github.com/repos/{}/releases/latest", repo_slug);

    let client = reqwest::blocking::Client::builder()
        .timeout(std::time::Duration::from_secs(8))
        .user_agent(format!("ACP-Conteo-Rust/{}", current_ver))
        .build()?;

    let resp = client.get(&url).send().context("No se pudo consultar GitHub Releases")?;
    if resp.status().as_u16() == 404 {
        return Ok(UpdateCheckInfo {
            has_update: false,
            current_version: current_ver.clone(),
            latest_version: current_ver,
            release_name: String::new(),
            release_notes: "Aún no hay versiones publicadas en GitHub Releases.".to_string(),
            download_url: String::new(),
            asset_name: String::new(),
            html_url: format!("https://github.com/{}/releases", repo_slug),
        });
    }
    if !resp.status().is_success() {
        return Err(anyhow!("GitHub respondió HTTP {}", resp.status()));
    }

    let rel: GhRelease = resp.json().context("Respuesta JSON inválida de GitHub")?;
    let latest_raw = rel.tag_name.unwrap_or_else(|| current_ver.clone());
    let latest_clean = latest_raw.trim().trim_start_matches(['v', 'V']).to_string();

    let assets = rel.assets.unwrap_or_default();
    let chosen = assets
        .iter()
        .find(|a| a.name.eq_ignore_ascii_case("ACP_Conteo_Rust.exe"))
        .or_else(|| assets.iter().find(|a| a.name.to_lowercase().ends_with(".exe")));

    let (download_url, asset_name) = chosen
        .map(|a| (a.browser_download_url.clone(), a.name.clone()))
        .unwrap_or_default();

    let has_update = parse_semver(&latest_clean) > parse_semver(&current_ver) && !download_url.is_empty();

    Ok(UpdateCheckInfo {
        has_update,
        current_version: current_ver,
        latest_version: latest_clean,
        release_name: rel.name.unwrap_or_default(),
        release_notes: rel.body.unwrap_or_default(),
        download_url,
        asset_name,
        html_url: rel.html_url.unwrap_or_default(),
    })
}

/// Descarga el nuevo .exe desde GitHub Release y prepara un script silencioso para reemplazar el ejecutable actual y reiniciar.
pub fn download_and_schedule_swap(download_url: &str) -> Result<PathBuf> {
    if !download_url.starts_with("https://") {
        return Err(anyhow!("URL de actualización inválida"));
    }
    let current_exe = std::env::current_exe().context("No se pudo ubicar el ejecutable actual")?;
    let tmp_dir = std::env::temp_dir().join("acp_conteo_updater");
    fs::create_dir_all(&tmp_dir)?;
    let new_exe = tmp_dir.join("ACP_Conteo_Rust_new.exe");

    let client = reqwest::blocking::Client::builder()
        .timeout(std::time::Duration::from_secs(180))
        .user_agent(format!("ACP-Conteo-Rust/{}", env!("CARGO_PKG_VERSION")))
        .build()?;

    let resp = client.get(download_url).send().context("Error descargando actualización")?;
    if !resp.status().is_success() {
        return Err(anyhow!("Error HTTP {} al descargar actualización", resp.status()));
    }
    let bytes = resp.bytes().context("Error leyendo bytes de actualización")?;
    if bytes.len() < 1_000_000 || &bytes[0..2] != b"MZ" {
        return Err(anyhow!(
            "El archivo descargado no parece ser un ejecutable válido de Windows ({} bytes)",
            bytes.len()
        ));
    }
    fs::write(&new_exe, &bytes)?;

    let bat_path = tmp_dir.join("apply_update.bat");
    let pid = std::process::id();
    let cur_str = current_exe.to_string_lossy().to_string();
    let new_str = new_exe.to_string_lossy().to_string();
    let bat_content = format!(
        "@echo off\r\n\
         :waitloop\r\n\
         tasklist /FI \"PID eq {pid}\" 2>NUL | find /I \"{pid}\" >NUL\r\n\
         if not errorlevel 1 (\r\n\
           timeout /t 1 /nobreak >NUL\r\n\
           goto waitloop\r\n\
         )\r\n\
         copy /Y \"{new_str}\" \"{cur_str}\" >NUL\r\n\
         if errorlevel 1 (\r\n\
           timeout /t 2 /nobreak >NUL\r\n\
           copy /Y \"{new_str}\" \"{cur_str}\" >NUL\r\n\
         )\r\n\
         del /F /Q \"{new_str}\" >NUL 2>&1\r\n\
         start \"\" \"{cur_str}\"\r\n\
         del /F /Q \"%~f0\" >NUL 2>&1\r\n"
    );
    fs::write(&bat_path, bat_content)?;

    #[cfg(target_os = "windows")]
    {
        use std::os::windows::process::CommandExt;
        const CREATE_NO_WINDOW: u32 = 0x08000000;
        Command::new("cmd")
            .args(["/C", &bat_path.to_string_lossy()])
            .creation_flags(CREATE_NO_WINDOW)
            .spawn()
            .context("No se pudo iniciar el script de actualización")?;
    }

    Ok(new_exe)
}
