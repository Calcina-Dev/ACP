use anyhow::{anyhow, Context, Result};
use serde::Serialize;
use std::fs;
use std::path::{Path, PathBuf};

use crate::config::{
    encode_graph_share_token, AppConfig, SourceSpec, DEFAULT_ONEDRIVE_PROG_DOWNLOAD_URL,
    DEFAULT_ONEDRIVE_PROG_URL,
};

#[derive(Debug, Clone, Serialize)]
pub struct ConnectionCheckItem {
    pub key: String,
    pub label: String,
    pub status: String, // "ok" | "warn" | "error"
    pub mode: String,   // "local" | "google_drive" | "onedrive" | "sharepoint" | "none"
    pub can_read: bool,
    pub can_write: bool,
    pub detail: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct ConnectionValidationReport {
    pub ok: bool,
    pub entorno: String,
    pub items: Vec<ConnectionCheckItem>,
}

fn build_http_client(timeout_secs: u64) -> Result<reqwest::blocking::Client> {
    reqwest::blocking::Client::builder()
        .cookie_store(true)
        .redirect(reqwest::redirect::Policy::limited(10))
        .user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36")
        .timeout(std::time::Duration::from_secs(timeout_secs))
        .build()
        .context("No se pudo inicializar cliente HTTP")
}

/// Descarga un archivo binario desde Google Drive usando su ID público.
pub fn download_google_drive_public(file_id: &str) -> Result<Vec<u8>> {
    let client = build_http_client(60)?;
    let url = format!(
        "https://drive.usercontent.google.com/download?id={}&export=download&confirm=t&nocache={}",
        file_id,
        chrono::Utc::now().timestamp()
    );
    let resp = client
        .get(&url)
        .send()
        .with_context(|| format!("Error conectando a Google Drive (ID: {})", file_id))?;
    if !resp.status().is_success() {
        return Err(anyhow!(
            "Google Drive devolvió HTTP {} para ID {}",
            resp.status(),
            file_id
        ));
    }
    let bytes = resp.bytes()?.to_vec();
    if bytes.len() < 1024 {
        return Err(anyhow!(
            "Respuesta de Google Drive demasiado pequeña ({} bytes). ¿El archivo es público?",
            bytes.len()
        ));
    }
    Ok(bytes)
}

/// Descarga un archivo .xlsx desde OneDrive personal (1drv.ms / onedrive.live.com) usando cookies.
pub fn download_onedrive_public_xlsx(remote_url: &str) -> Result<Vec<u8>> {
    let client = build_http_client(60)?;
    let share_url = remote_url.trim();

    // Caso conocido ACP o enlace directo download.aspx
    let download_url = if share_url == DEFAULT_ONEDRIVE_PROG_URL {
        let _ = client.get(share_url).send();
        DEFAULT_ONEDRIVE_PROG_DOWNLOAD_URL.to_string()
    } else if share_url.to_lowercase().contains("download.aspx")
        || share_url.to_lowercase().contains("download=1")
    {
        share_url.to_string()
    } else {
        // Seguir redirección para descubrir URL final y forzar descarga
        let first = client.get(share_url).send()?;
        let final_url = first.url().to_string();
        if final_url.contains('?') {
            format!("{}&download=1", final_url)
        } else {
            format!("{}?download=1", final_url)
        }
    };

    let resp = client
        .get(&download_url)
        .send()
        .context("Error de red descargando desde OneDrive")?;
    if !resp.status().is_success() {
        return Err(anyhow!("OneDrive devolvió HTTP {}", resp.status()));
    }
    let bytes = resp.bytes()?.to_vec();
    if bytes.len() < 20_000 || !bytes.starts_with(&[0x50, 0x4B, 0x03, 0x04]) {
        return Err(anyhow!(
            "OneDrive no devolvió un archivo .xlsx válido ({} bytes).",
            bytes.len()
        ));
    }
    Ok(bytes)
}

/// Descarga un archivo desde SharePoint / OneDrive Corporativo usando Microsoft Graph `/shares/{token}/driveItem/content`.
pub fn download_graph_share_file(share_url: &str, access_token: &str) -> Result<Vec<u8>> {
    let client = build_http_client(90)?;
    let token = encode_graph_share_token(share_url);
    let url = format!(
        "https://graph.microsoft.com/v1.0/shares/{}/driveItem/content",
        token
    );
    let resp = client
        .get(&url)
        .bearer_auth(access_token)
        .send()
        .context("Error descargando desde Microsoft Graph (SharePoint/OneDrive)")?;
    if !resp.status().is_success() {
        let status = resp.status();
        let body = resp.text().unwrap_or_default();
        return Err(anyhow!("Microsoft Graph HTTP {}: {}", status, body));
    }
    Ok(resp.bytes()?.to_vec())
}

/// Sube un archivo (soporta >4MB vía `createUploadSession`) a SharePoint / OneDrive Corporativo con Microsoft Graph.
pub fn upload_graph_share_file(share_url: &str, bytes: &[u8], access_token: &str) -> Result<String> {
    let client = build_http_client(120)?;
    let token = encode_graph_share_token(share_url);

    if bytes.len() <= 3_500_000 {
        let url = format!(
            "https://graph.microsoft.com/v1.0/shares/{}/driveItem/content",
            token
        );
        let resp = client
            .put(&url)
            .bearer_auth(access_token)
            .header("Content-Type", "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
            .body(bytes.to_vec())
            .send()
            .context("Error subiendo archivo a SharePoint/OneDrive")?;
        if !resp.status().is_success() {
            let st = resp.status();
            let txt = resp.text().unwrap_or_default();
            return Err(anyhow!("Error subida Graph HTTP {}: {}", st, txt));
        }
        return Ok("Subido a SharePoint/OneDrive (PUT directo)".to_string());
    }

    // Subida por fragmentos (Upload Session) para archivos > 3.5 MB
    let session_url = format!(
        "https://graph.microsoft.com/v1.0/shares/{}/driveItem/createUploadSession",
        token
    );
    let session_resp = client
        .post(&session_url)
        .bearer_auth(access_token)
        .json(&serde_json::json!({
            "item": { "@microsoft.graph.conflictBehavior": "replace" }
        }))
        .send()
        .context("Error creando sesión de subida en Microsoft Graph")?;
    if !session_resp.status().is_success() {
        let st = session_resp.status();
        let txt = session_resp.text().unwrap_or_default();
        return Err(anyhow!("createUploadSession HTTP {}: {}", st, txt));
    }
    let session_json: serde_json::Value = session_resp.json()?;
    let upload_url = session_json
        .get("uploadUrl")
        .and_then(|v| v.as_str())
        .ok_or_else(|| anyhow!("Microsoft Graph no devolvió uploadUrl"))?;

    let total = bytes.len();
    let chunk_size: usize = 3_276_800; // múltiplo de 320 KiB (3.2 MiB)
    let mut offset = 0usize;
    while offset < total {
        let end = (offset + chunk_size).min(total);
        let chunk = bytes[offset..end].to_vec();
        let range_hdr = format!("bytes {}-{}/{}", offset, end - 1, total);
        let put_resp = client
            .put(upload_url)
            .header("Content-Length", chunk.len().to_string())
            .header("Content-Range", range_hdr)
            .body(chunk)
            .send()
            .context("Error enviando fragmento a SharePoint/OneDrive")?;
        if !put_resp.status().is_success() {
            let st = put_resp.status();
            let txt = put_resp.text().unwrap_or_default();
            return Err(anyhow!("Error fragmento Graph HTTP {}: {}", st, txt));
        }
        offset = end;
    }

    Ok("Subido a SharePoint/OneDrive (Upload Session)".to_string())
}

/// Descarga el archivo especificado por `SourceSpec` a `destino_local`.
/// Prioriza `local_path` si existe en esta PC; si no existe, hace fallback automático a la nube.
pub fn fetch_source_to_file(
    spec: &SourceSpec,
    destino_local: &Path,
    ms_access_token: Option<&str>,
) -> Result<(usize, String)> {
    // 1. Modo local / carpeta sincronizada (G:, OneDrive Sync, SharePoint Sync)
    if !spec.local_path.trim().is_empty() {
        let lp = Path::new(spec.local_path.trim());
        if lp.is_file() {
            if let Some(parent) = destino_local.parent() {
                fs::create_dir_all(parent)?;
            }
            if lp != destino_local {
                fs::copy(lp, destino_local)?;
            }
            let sz = fs::metadata(destino_local)?.len() as usize;
            return Ok((sz, format!("Local/Sincronizado ({})", lp.display())));
        }
    }

    // 2. Fallback nube (PC sin OneDrive / sin G:)
    let prov = spec.detected_provider.as_str();
    let bytes = match prov {
        "google_drive" => {
            if spec.resolved_id.is_empty() {
                return Err(anyhow!("Falta el ID de Google Drive en la configuración."));
            }
            download_google_drive_public(&spec.resolved_id)?
        }
        "sharepoint" => {
            let tok = ms_access_token.ok_or_else(|| {
                anyhow!("Se requiere iniciar sesión con Microsoft para acceder a SharePoint.")
            })?;
            download_graph_share_file(&spec.remote_url, tok)?
        }
        "onedrive" => {
            if let Some(tok) = ms_access_token {
                // Intentar Graph primero si es enlace corporativo; si falla, cookie public
                download_graph_share_file(&spec.remote_url, tok)
                    .or_else(|_| download_onedrive_public_xlsx(&spec.remote_url))?
            } else {
                download_onedrive_public_xlsx(&spec.remote_url)?
            }
        }
        _ => {
            return Err(anyhow!(
                "No se encontró la ruta local ni una URL remota válida configurada."
            ));
        }
    };

    if let Some(parent) = destino_local.parent() {
        fs::create_dir_all(parent)?;
    }
    fs::write(destino_local, &bytes)?;
    Ok((bytes.len(), format!("Nube ({})", prov)))
}

/// Resuelve la ruta local del Excel BD si existe en esta PC.
pub fn resolve_local_excel_bd(cfg: &AppConfig, es_prod: bool) -> Option<PathBuf> {
    let spec = &cfg.env_sources(es_prod).excel_bd;
    if !spec.local_path.trim().is_empty() {
        let p = PathBuf::from(spec.local_path.trim());
        if p.is_file() {
            return Some(p);
        }
    }
    None
}

/// Valida la conectividad real de todas las fuentes configuradas para el entorno indicado.
pub fn validate_config_connections(
    cfg: &AppConfig,
    es_prod: bool,
    ms_access_token: Option<&str>,
) -> ConnectionValidationReport {
    let env_lbl = if es_prod { "PRODUCCIÓN" } else { "TEST" }.to_string();
    let src = cfg.env_sources(es_prod);
    let mut items = Vec::new();

    // 1. Carpeta de caché local (.json.gz) — crearla automáticamente si no existe todavía
    let data_dir = Path::new(cfg.local_data_dir.trim());
    if !cfg.local_data_dir.trim().is_empty() && !data_dir.exists() {
        let _ = fs::create_dir_all(data_dir);
    }
    let data_ok = if data_dir.is_dir() {
        let probe = data_dir.join(".acp_write_probe.tmp");
        let w = fs::write(&probe, b"ok").is_ok();
        let _ = fs::remove_file(&probe);
        (true, w)
    } else {
        (false, false)
    };
    items.push(ConnectionCheckItem {
        key: "local_data_dir".to_string(),
        label: "Carpeta de datos local (.json.gz)".to_string(),
        status: if data_ok.0 && data_ok.1 { "ok" } else { "error" }.to_string(),
        mode: "local".to_string(),
        can_read: data_ok.0,
        can_write: data_ok.1,
        detail: if data_ok.0 && data_ok.1 {
            format!("Lectura y escritura OK ({})", data_dir.display())
        } else {
            format!("No accesible o sin permisos de escritura: {}", data_dir.display())
        },
    });

    // 2. Excel Maestro BD
    items.push(check_file_source(
        "excel_bd",
        &format!("Excel Maestro BD ({})", env_lbl),
        &src.excel_bd,
        ms_access_token,
        true,
    ));

    // 3. Carpeta de Programaciones Históricas
    items.push(check_folder_source(
        "carpeta_programaciones",
        "Carpeta Programaciones Históricas",
        &src.carpeta_programaciones,
        ms_access_token,
    ));

    // 4. Programación Semana Actual
    items.push(check_file_source(
        "prog_semana_actual",
        "Programación Semana Actual (.xlsx)",
        &src.prog_semana_actual,
        ms_access_token,
        false,
    ));

    let ok = items.iter().all(|i| i.status != "error");
    ConnectionValidationReport {
        ok,
        entorno: env_lbl,
        items,
    }
}

fn check_file_source(
    key: &str,
    label: &str,
    spec: &SourceSpec,
    ms_access_token: Option<&str>,
    needs_write: bool,
) -> ConnectionCheckItem {
    // Revisar local primero
    if !spec.local_path.trim().is_empty() {
        let p = Path::new(spec.local_path.trim());
        if p.is_file() {
            let can_write = fs::OpenOptions::new().append(true).open(p).is_ok();
            let status = if !needs_write || can_write { "ok" } else { "warn" };
            return ConnectionCheckItem {
                key: key.to_string(),
                label: label.to_string(),
                status: status.to_string(),
                mode: "local".to_string(),
                can_read: true,
                can_write,
                detail: if can_write {
                    format!("Archivo local accesible (Lectura/Escritura): {}", p.display())
                } else {
                    format!("Archivo local solo lectura (¿abierto en Excel?): {}", p.display())
                },
            };
        }
    }

    // Fallback remoto
    if !spec.remote_url.trim().is_empty() {
        match spec.detected_provider.as_str() {
            "google_drive" => {
                if spec.resolved_id.is_empty() {
                    return ConnectionCheckItem {
                        key: key.to_string(),
                        label: label.to_string(),
                        status: "error".to_string(),
                        mode: "google_drive".to_string(),
                        can_read: false,
                        can_write: false,
                        detail: "URL de Google Drive sin ID válido.".to_string(),
                    };
                }
                let client = build_http_client(15);
                let url = format!(
                    "https://drive.usercontent.google.com/download?id={}&export=download&confirm=t",
                    spec.resolved_id
                );
                let ok_head = client
                    .ok()
                    .and_then(|c| c.head(&url).send().ok())
                    .map(|r| r.status().is_success() || r.status().as_u16() == 303)
                    .unwrap_or(false);
                let status = if ok_head {
                    if needs_write { "warn" } else { "ok" }
                } else {
                    "error"
                };
                return ConnectionCheckItem {
                    key: key.to_string(),
                    label: label.to_string(),
                    status: status.to_string(),
                    mode: "google_drive".to_string(),
                    can_read: ok_head,
                    can_write: false,
                    detail: if ok_head {
                        if needs_write {
                            format!(
                                "ID {} accesible en modo lectura (sin G: local no permite escritura directa en Google Drive).",
                                spec.resolved_id
                            )
                        } else {
                            format!("Google Drive accesible (ID: {})", spec.resolved_id)
                        }
                    } else {
                        format!("No se pudo acceder a Google Drive ID {}.", spec.resolved_id)
                    },
                };
            }
            "sharepoint" => {
                let Some(tok) = ms_access_token else {
                    return ConnectionCheckItem {
                        key: key.to_string(),
                        label: label.to_string(),
                        status: "warn".to_string(),
                        mode: "sharepoint".to_string(),
                        can_read: false,
                        can_write: false,
                        detail: "Inicia sesión con Microsoft para validar acceso a SharePoint.".to_string(),
                    };
                };
                let token = encode_graph_share_token(&spec.remote_url);
                let meta_url = format!("https://graph.microsoft.com/v1.0/shares/{}/driveItem", token);
                let res = build_http_client(15)
                    .ok()
                    .and_then(|c| c.get(&meta_url).bearer_auth(tok).send().ok());
                let ok_sp = res.as_ref().map(|r| r.status().is_success()).unwrap_or(false);
                return ConnectionCheckItem {
                    key: key.to_string(),
                    label: label.to_string(),
                    status: if ok_sp { "ok" } else { "error" }.to_string(),
                    mode: "sharepoint".to_string(),
                    can_read: ok_sp,
                    can_write: ok_sp,
                    detail: if ok_sp {
                        "SharePoint conectado vía Microsoft Graph (Lectura/Escritura).".to_string()
                    } else {
                        format!(
                            "Error validando SharePoint (HTTP {:?}). Verifica permisos del enlace.",
                            res.map(|r| r.status().as_u16())
                        )
                    },
                };
            }
            "onedrive" => {
                let ok_od = build_http_client(15)
                    .ok()
                    .and_then(|c| c.get(&spec.remote_url).send().ok())
                    .map(|r| r.status().is_success())
                    .unwrap_or(false);
                return ConnectionCheckItem {
                    key: key.to_string(),
                    label: label.to_string(),
                    status: if ok_od { "ok" } else { "error" }.to_string(),
                    mode: "onedrive".to_string(),
                    can_read: ok_od,
                    can_write: false,
                    detail: if ok_od {
                        "Enlace de OneDrive accesible (Lectura).".to_string()
                    } else {
                        "No se pudo conectar al enlace de OneDrive.".to_string()
                    },
                };
            }
            _ => {}
        }
    }

    ConnectionCheckItem {
        key: key.to_string(),
        label: label.to_string(),
        status: "error".to_string(),
        mode: "none".to_string(),
        can_read: false,
        can_write: false,
        detail: "No existe la ruta local en esta PC y no hay URL remota configurada.".to_string(),
    }
}

fn check_folder_source(
    key: &str,
    label: &str,
    spec: &SourceSpec,
    ms_access_token: Option<&str>,
) -> ConnectionCheckItem {
    if !spec.local_path.trim().is_empty() {
        let p = Path::new(spec.local_path.trim());
        if p.is_dir() {
            let count = fs::read_dir(p)
                .map(|rd| {
                    rd.flatten()
                        .filter(|e| {
                            e.file_name()
                                .to_string_lossy()
                                .to_lowercase()
                                .ends_with(".xlsx")
                        })
                        .count()
                })
                .unwrap_or(0);
            return ConnectionCheckItem {
                key: key.to_string(),
                label: label.to_string(),
                status: "ok".to_string(),
                mode: "local".to_string(),
                can_read: true,
                can_write: false,
                detail: format!("Carpeta accesible ({} archivos .xlsx encontrados)", count),
            };
        }
    }

    if !spec.remote_url.trim().is_empty() {
        if spec.detected_provider == "sharepoint" {
            if let Some(tok) = ms_access_token {
                let token = encode_graph_share_token(&spec.remote_url);
                let url = format!("https://graph.microsoft.com/v1.0/shares/{}/driveItem/children", token);
                let ok_sp = build_http_client(15)
                    .ok()
                    .and_then(|c| c.get(&url).bearer_auth(tok).send().ok())
                    .map(|r| r.status().is_success())
                    .unwrap_or(false);
                return ConnectionCheckItem {
                    key: key.to_string(),
                    label: label.to_string(),
                    status: if ok_sp { "ok" } else { "error" }.to_string(),
                    mode: "sharepoint".to_string(),
                    can_read: ok_sp,
                    can_write: false,
                    detail: if ok_sp {
                        "Carpeta SharePoint conectada vía Microsoft Graph.".to_string()
                    } else {
                        "No se pudo listar la carpeta en SharePoint.".to_string()
                    },
                };
            }
            return ConnectionCheckItem {
                key: key.to_string(),
                label: label.to_string(),
                status: "warn".to_string(),
                mode: "sharepoint".to_string(),
                can_read: false,
                can_write: false,
                detail: "Inicia sesión con Microsoft para validar carpeta SharePoint.".to_string(),
            };
        }
        return ConnectionCheckItem {
            key: key.to_string(),
            label: label.to_string(),
            status: "warn".to_string(),
            mode: spec.detected_provider.clone(),
            can_read: true,
            can_write: false,
            detail: "Sin carpeta local en esta PC; se usarán históricos en caché local.".to_string(),
        };
    }

    ConnectionCheckItem {
        key: key.to_string(),
        label: label.to_string(),
        status: "warn".to_string(),
        mode: "none".to_string(),
        can_read: false,
        can_write: false,
        detail: "Carpeta local no encontrada en esta PC (opcional si usas caché local).".to_string(),
    }
}
