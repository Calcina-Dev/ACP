use anyhow::{anyhow, Context, Result};
use serde::{Deserialize, Serialize};
use std::fs;
use std::io::Read;
use std::path::PathBuf;
use std::process::Command;
use std::time::Duration;

pub const DEFAULT_GITHUB_REPO: &str = "Calcina-Dev/ACP";
pub const EXPECTED_ASSET_NAME: &str = "ACP_Dashboard_Rust.exe";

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
    draft: Option<bool>,
    prerelease: Option<bool>,
    assets: Option<Vec<GhAsset>>,
}

#[derive(Debug, Deserialize)]
struct GhAsset {
    name: String,
    browser_download_url: String,
}

fn extract_semver_str(tag: &str) -> String {
    let mut s = tag.trim();
    for prefix in ["dashboard-v", "dashboard_v", "dashboard-", "dashboard_", "v"] {
        if s.len() >= prefix.len() && s[..prefix.len()].eq_ignore_ascii_case(prefix) {
            s = &s[prefix.len()..];
            break;
        }
    }
    s.trim_start_matches(['v', 'V']).to_string()
}

fn parse_semver(s: &str) -> (u32, u32, u32) {
    let clean = extract_semver_str(s);
    let mut parts = clean.split('.');
    let major = parts
        .next()
        .and_then(|x| {
            x.chars()
                .take_while(|c| c.is_ascii_digit())
                .collect::<String>()
                .parse()
                .ok()
        })
        .unwrap_or(0);
    let minor = parts
        .next()
        .and_then(|x| {
            x.chars()
                .take_while(|c| c.is_ascii_digit())
                .collect::<String>()
                .parse()
                .ok()
        })
        .unwrap_or(0);
    let patch = parts
        .next()
        .and_then(|x| {
            x.chars()
                .take_while(|c| c.is_ascii_digit())
                .collect::<String>()
                .parse()
                .ok()
        })
        .unwrap_or(0);
    (major, minor, patch)
}

pub fn check_latest_github_release(repo: Option<&str>) -> Result<UpdateCheckInfo> {
    let repo_slug = repo
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .unwrap_or(DEFAULT_GITHUB_REPO);
    let current_ver = env!("CARGO_PKG_VERSION").to_string();
    let url = format!(
        "https://api.github.com/repos/{}/releases?per_page=30",
        repo_slug
    );

    let agent = ureq::AgentBuilder::new()
        .timeout_connect(Duration::from_secs(8))
        .timeout_read(Duration::from_secs(12))
        .build();

    let resp = match agent
        .get(&url)
        .set("User-Agent", &format!("ACP-Dashboard-Rust/{}", current_ver))
        .set("Accept", "application/vnd.github+json")
        .call()
    {
        Ok(r) => r,
        Err(ureq::Error::Status(404, _)) => {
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
        Err(ureq::Error::Status(code, _)) => {
            return Err(anyhow!("GitHub respondió HTTP {}", code));
        }
        Err(e) => {
            return Err(anyhow!("No se pudo consultar GitHub Releases: {}", e));
        }
    };

    let body = resp
        .into_string()
        .context("Error leyendo respuesta de GitHub")?;
    let releases: Vec<GhRelease> =
        serde_json::from_str(&body).context("Respuesta JSON inválida de GitHub")?;

    // Buscar el release publicado (no borrador, no pre-release) con mayor versión semver
    // que contenga el binario ACP_Dashboard_Rust.exe (compatible con tags dashboard-v* y v*).
    let mut best: Option<((u32, u32, u32), &GhRelease, &GhAsset)> = None;
    for rel in &releases {
        if rel.draft.unwrap_or(false) || rel.prerelease.unwrap_or(false) {
            continue;
        }
        let Some(assets) = rel.assets.as_ref() else {
            continue;
        };
        let Some(asset) = assets
            .iter()
            .find(|a| a.name.eq_ignore_ascii_case(EXPECTED_ASSET_NAME))
        else {
            continue;
        };
        let tag = rel.tag_name.as_deref().unwrap_or("");
        let ver = parse_semver(tag);
        if best.as_ref().map(|(bv, _, _)| ver > *bv).unwrap_or(true) {
            best = Some((ver, rel, asset));
        }
    }

    let Some((best_ver, rel, asset)) = best else {
        return Ok(UpdateCheckInfo {
            has_update: false,
            current_version: current_ver.clone(),
            latest_version: current_ver,
            release_name: String::new(),
            release_notes:
                "Aún no hay versiones de ACP Dashboard Rust publicadas en GitHub Releases."
                    .to_string(),
            download_url: String::new(),
            asset_name: String::new(),
            html_url: format!("https://github.com/{}/releases", repo_slug),
        });
    };

    let latest_clean = rel
        .tag_name
        .as_deref()
        .map(extract_semver_str)
        .filter(|s| !s.is_empty())
        .unwrap_or_else(|| format!("{}.{}.{}", best_ver.0, best_ver.1, best_ver.2));

    let download_url = asset.browser_download_url.clone();
    let asset_name = asset.name.clone();
    let has_update = best_ver > parse_semver(&current_ver) && !download_url.is_empty();

    Ok(UpdateCheckInfo {
        has_update,
        current_version: current_ver,
        latest_version: latest_clean,
        release_name: rel.name.clone().unwrap_or_default(),
        release_notes: rel.body.clone().unwrap_or_default(),
        download_url,
        asset_name,
        html_url: rel.html_url.clone().unwrap_or_default(),
    })
}

/// Descarga el nuevo .exe desde GitHub Release y prepara un script silencioso para reemplazar el ejecutable actual y reiniciar.
pub fn download_and_schedule_swap(download_url: &str) -> Result<PathBuf> {
    if !download_url.starts_with("https://") {
        return Err(anyhow!("URL de actualización inválida"));
    }
    let current_exe =
        std::env::current_exe().context("No se pudo ubicar el ejecutable actual")?;
    let tmp_dir = std::env::temp_dir().join("acp_dashboard_updater");
    fs::create_dir_all(&tmp_dir)?;
    let new_exe = tmp_dir.join("ACP_Dashboard_Rust_new.exe");

    let agent = ureq::AgentBuilder::new()
        .timeout_connect(Duration::from_secs(20))
        .timeout_read(Duration::from_secs(180))
        .build();

    let resp = agent
        .get(download_url)
        .set(
            "User-Agent",
            &format!("ACP-Dashboard-Rust/{}", env!("CARGO_PKG_VERSION")),
        )
        .call()
        .map_err(|e| anyhow!("Error descargando actualización: {}", e))?;

    let mut bytes = Vec::new();
    resp.into_reader()
        .read_to_end(&mut bytes)
        .context("Error leyendo bytes de actualización")?;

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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_dashboard_and_standard_tags() {
        assert_eq!(extract_semver_str("dashboard-v0.1.2"), "0.1.2");
        assert_eq!(extract_semver_str("DASHBOARD-V1.2.3"), "1.2.3");
        assert_eq!(extract_semver_str("v0.1.13"), "0.1.13");
        assert_eq!(parse_semver("dashboard-v0.1.2"), (0, 1, 2));
        assert!(parse_semver("dashboard-v0.1.2") > parse_semver("0.1.0"));
        assert!(parse_semver("dashboard-v0.2.0") > parse_semver("dashboard-v0.1.9"));
    }
}
