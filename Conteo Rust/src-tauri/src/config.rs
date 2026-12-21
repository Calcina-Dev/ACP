use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};
use std::fs;
use std::path::{Path, PathBuf};

pub const DEFAULT_TENANT_ID: &str = "3c586c27-1b25-4702-b241-05b43575a9c8";
pub const DEFAULT_CLIENT_ID: &str = "f1a6efd3-455a-4278-b5bb-6ad62a75d816";
pub const DEFAULT_ALLOWED_DOMAIN: &str = "acpagro.com";

pub const DEFAULT_DIR_HISTORICO_PROG: &str =
    r"G:\Unidades compartidas\Compartido Proyecciones\3.- Arándano\Campaña 26-27\Programaciones";
pub const DEFAULT_EXCEL_PROD_LOCAL: &str =
    r"G:\Unidades compartidas\Compartido Proyecciones\3.- Arándano\Campaña 26-27\Conteo de Fruta\Conteo_de_Fruta_2026.xlsx";
pub const DEFAULT_EXCEL_TEST_LOCAL: &str =
    r"G:\Unidades compartidas\Compartido Proyecciones\3.- Arándano\Campaña 26-27\Conteo de Fruta\Conteo_de_Fruta_test.xlsx";

pub const DEFAULT_EXCEL_PROD_GDRIVE_URL: &str =
    "https://drive.google.com/file/d/173-yuVFnwshv-2QTCAZTGmVv3vB8nwIe/view";
pub const DEFAULT_EXCEL_TEST_GDRIVE_URL: &str =
    "https://drive.google.com/file/d/1_rFAG0HJ9t-x4czcTy6bn1rVMpn8lrw6/view";
pub const DEFAULT_ONEDRIVE_PROG_URL: &str =
    "https://1drv.ms/x/c/4f15292e096846ac/IQDAEAynv_YnQKz_lzkK1kqMAfF9K8lv15zZIiGvWQ4KkqY?e=E67uFw";
pub const DEFAULT_ONEDRIVE_PROG_DOWNLOAD_URL: &str =
    "https://onedrive.live.com/personal/4f15292e096846ac/_layouts/15/download.aspx?UniqueId=a70c10c0-f6bf-4027-acff-97390ad64a8c";

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct SourceSpec {
    /// Ruta local o sincronizada en Windows (G:\..., C:\Users\...\OneDrive\..., etc.)
    #[serde(default)]
    pub local_path: String,
    /// URL en la nube (Google Drive, OneDrive o SharePoint) para PCs sin cliente local
    #[serde(default)]
    pub remote_url: String,
    /// ID extraído automáticamente desde `remote_url` (Google Drive file/folder ID, OneDrive UniqueId, etc.)
    #[serde(default)]
    pub resolved_id: String,
    /// Proveedor detectado: "local" | "google_drive" | "onedrive" | "sharepoint" | "auto"
    #[serde(default)]
    pub detected_provider: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EnvSourcesConfig {
    pub excel_bd: SourceSpec,
    pub carpeta_programaciones: SourceSpec,
    pub prog_semana_actual: SourceSpec,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MicrosoftAuthConfig {
    #[serde(default)]
    pub enabled: bool,
    #[serde(default = "default_tenant_id")]
    pub tenant_id: String,
    #[serde(default = "default_client_id")]
    pub client_id: String,
    #[serde(default = "default_allowed_domain")]
    pub allowed_domain: String,
}

fn default_tenant_id() -> String {
    DEFAULT_TENANT_ID.to_string()
}
fn default_client_id() -> String {
    DEFAULT_CLIENT_ID.to_string()
}
fn default_allowed_domain() -> String {
    DEFAULT_ALLOWED_DOMAIN.to_string()
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AppConfig {
    #[serde(default)]
    pub is_configured: bool,
    #[serde(default = "default_env")]
    pub entorno_default: String,
    #[serde(default)]
    pub local_data_dir: String,
    #[serde(default)]
    pub microsoft_auth: MicrosoftAuthConfig,
    pub prod: EnvSourcesConfig,
    pub test: EnvSourcesConfig,
}

fn default_env() -> String {
    "test".to_string()
}

impl Default for MicrosoftAuthConfig {
    fn default() -> Self {
        Self {
            enabled: false,
            tenant_id: DEFAULT_TENANT_ID.to_string(),
            client_id: DEFAULT_CLIENT_ID.to_string(),
            allowed_domain: DEFAULT_ALLOWED_DOMAIN.to_string(),
        }
    }
}

impl Default for AppConfig {
    fn default() -> Self {
        let mut prod_xl = SourceSpec {
            local_path: DEFAULT_EXCEL_PROD_LOCAL.to_string(),
            remote_url: DEFAULT_EXCEL_PROD_GDRIVE_URL.to_string(),
            resolved_id: String::new(),
            detected_provider: String::new(),
        };
        enrich_source_spec(&mut prod_xl);

        let mut test_xl = SourceSpec {
            local_path: DEFAULT_EXCEL_TEST_LOCAL.to_string(),
            remote_url: DEFAULT_EXCEL_TEST_GDRIVE_URL.to_string(),
            resolved_id: String::new(),
            detected_provider: String::new(),
        };
        enrich_source_spec(&mut test_xl);

        let mut prog_hist = SourceSpec {
            local_path: DEFAULT_DIR_HISTORICO_PROG.to_string(),
            remote_url: String::new(),
            resolved_id: String::new(),
            detected_provider: "local".to_string(),
        };
        enrich_source_spec(&mut prog_hist);

        let mut prog_sem = SourceSpec {
            local_path: String::new(),
            remote_url: DEFAULT_ONEDRIVE_PROG_URL.to_string(),
            resolved_id: String::new(),
            detected_provider: String::new(),
        };
        enrich_source_spec(&mut prog_sem);

        let env_val = std::env::var("CONTEO_ENV").unwrap_or_else(|_| "test".to_string());
        let env_clean = if matches!(env_val.trim().to_lowercase().as_str(), "produccion" | "prod") {
            "produccion".to_string()
        } else {
            "test".to_string()
        };

        Self {
            is_configured: false,
            entorno_default: env_clean,
            local_data_dir: crate::data_store::resolve_data_dir()
                .to_string_lossy()
                .to_string(),
            microsoft_auth: MicrosoftAuthConfig::default(),
            prod: EnvSourcesConfig {
                excel_bd: prod_xl,
                carpeta_programaciones: prog_hist.clone(),
                prog_semana_actual: prog_sem.clone(),
            },
            test: EnvSourcesConfig {
                excel_bd: test_xl,
                carpeta_programaciones: prog_hist,
                prog_semana_actual: prog_sem,
            },
        }
    }
}

impl AppConfig {
    pub fn env_sources(&self, es_prod: bool) -> &EnvSourcesConfig {
        if es_prod {
            &self.prod
        } else {
            &self.test
        }
    }

    pub fn normalize_all(&mut self) {
        enrich_source_spec(&mut self.prod.excel_bd);
        enrich_source_spec(&mut self.prod.carpeta_programaciones);
        enrich_source_spec(&mut self.prod.prog_semana_actual);
        enrich_source_spec(&mut self.test.excel_bd);
        enrich_source_spec(&mut self.test.carpeta_programaciones);
        enrich_source_spec(&mut self.test.prog_semana_actual);
        if self.microsoft_auth.tenant_id.trim().is_empty() {
            self.microsoft_auth.tenant_id = DEFAULT_TENANT_ID.to_string();
        }
        if self.microsoft_auth.client_id.trim().is_empty() {
            self.microsoft_auth.client_id = DEFAULT_CLIENT_ID.to_string();
        }
        if self.microsoft_auth.allowed_domain.trim().is_empty() {
            self.microsoft_auth.allowed_domain = DEFAULT_ALLOWED_DOMAIN.to_string();
        }
    }
}

pub fn config_dir_path() -> PathBuf {
    dirs::config_dir()
        .unwrap_or_else(|| PathBuf::from("."))
        .join("ACP_Conteo_Rust")
}

pub fn config_file_path() -> PathBuf {
    config_dir_path().join("storage_config.json")
}

pub fn load_app_config() -> AppConfig {
    let p = config_file_path();
    if p.exists() {
        if let Ok(txt) = fs::read_to_string(&p) {
            if let Ok(mut cfg) = serde_json::from_str::<AppConfig>(&txt) {
                cfg.normalize_all();
                return cfg;
            }
        }
    }
    AppConfig::default()
}

pub fn save_app_config(cfg: &AppConfig) -> Result<()> {
    let dir = config_dir_path();
    fs::create_dir_all(&dir)
        .with_context(|| format!("No se pudo crear carpeta de configuración {}", dir.display()))?;
    let p = config_file_path();
    let json = serde_json::to_string_pretty(cfg)?;
    fs::write(&p, json)
        .with_context(|| format!("No se pudo guardar configuración en {}", p.display()))?;
    Ok(())
}

#[derive(Debug, Clone, Serialize)]
pub struct ParsedSourceInfo {
    pub provider: String, // "local" | "google_drive" | "onedrive" | "sharepoint" | "unknown"
    pub is_url: bool,
    pub is_folder: bool,
    pub resolved_id: String,
    pub normalized_url: String,
    pub local_exists: bool,
    pub summary: String,
}

/// Analiza automáticamente cualquier ruta local o URL (Google Drive, OneDrive, SharePoint)
/// y extrae el proveedor y el ID público cuando aplique.
pub fn parse_source_input(raw: &str) -> ParsedSourceInfo {
    let trimmed = raw.trim().trim_matches('"');
    if trimmed.is_empty() {
        return ParsedSourceInfo {
            provider: "unknown".to_string(),
            is_url: false,
            is_folder: false,
            resolved_id: String::new(),
            normalized_url: String::new(),
            local_exists: false,
            summary: "Vacío".to_string(),
        };
    }

    let low = trimmed.to_lowercase();
    if low.starts_with("http://") || low.starts_with("https://") {
        // 1. Google Drive
        if low.contains("drive.google.com")
            || low.contains("docs.google.com")
            || low.contains("drive.usercontent.google.com")
        {
            let is_folder = low.contains("/folders/");
            let id = extract_google_drive_id(trimmed).unwrap_or_default();
            let summary = if id.is_empty() {
                "URL de Google Drive detectada (no se pudo extraer ID)".to_string()
            } else if is_folder {
                format!("Google Drive (Carpeta) · ID: {}", id)
            } else {
                format!("Google Drive (Archivo) · ID: {}", id)
            };
            return ParsedSourceInfo {
                provider: "google_drive".to_string(),
                is_url: true,
                is_folder,
                resolved_id: id,
                normalized_url: trimmed.to_string(),
                local_exists: false,
                summary,
            };
        }

        // 2. SharePoint / OneDrive for Business (*.sharepoint.com)
        if low.contains(".sharepoint.com") {
            let is_folder = low.contains(":f:") || low.contains("forms/allitems");
            let share_token = encode_graph_share_token(trimmed);
            return ParsedSourceInfo {
                provider: "sharepoint".to_string(),
                is_url: true,
                is_folder,
                resolved_id: share_token,
                normalized_url: trimmed.to_string(),
                local_exists: false,
                summary: if is_folder {
                    "SharePoint / OneDrive Corporativo (Carpeta · Microsoft Graph)".to_string()
                } else {
                    "SharePoint / OneDrive Corporativo (Archivo · Microsoft Graph)".to_string()
                },
            };
        }

        // 3. OneDrive Personal (1drv.ms / onedrive.live.com)
        if low.contains("1drv.ms") || low.contains("onedrive.live.com") {
            let uid = extract_query_param(trimmed, "uniqueid")
                .or_else(|| extract_query_param(trimmed, "resid"))
                .unwrap_or_else(|| encode_graph_share_token(trimmed));
            return ParsedSourceInfo {
                provider: "onedrive".to_string(),
                is_url: true,
                is_folder: false,
                resolved_id: uid,
                normalized_url: trimmed.to_string(),
                local_exists: false,
                summary: "OneDrive (Enlace compartido detectado)".to_string(),
            };
        }

        return ParsedSourceInfo {
            provider: "http".to_string(),
            is_url: true,
            is_folder: false,
            resolved_id: String::new(),
            normalized_url: trimmed.to_string(),
            local_exists: false,
            summary: "URL HTTP genérica".to_string(),
        };
    }

    // 4. ID crudo de Google Drive (20-60 chars alfanuméricos + _ - sin separadores de ruta)
    if trimmed.len() >= 20
        && trimmed.len() <= 64
        && !trimmed.contains('\\')
        && !trimmed.contains('/')
        && !trimmed.contains(':')
        && !trimmed.contains(' ')
        && trimmed
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
    {
        return ParsedSourceInfo {
            provider: "google_drive".to_string(),
            is_url: false,
            is_folder: false,
            resolved_id: trimmed.to_string(),
            normalized_url: format!("https://drive.google.com/file/d/{}/view", trimmed),
            local_exists: false,
            summary: format!("ID de Google Drive detectado: {}", trimmed),
        };
    }

    // 5. Ruta local o sincronizada Windows (G:\, C:\Users\...\OneDrive..., \\server\...)
    let p = Path::new(trimmed);
    let exists = p.exists();
    let is_folder = p.is_dir();
    let sync_hint = if low.contains("onedrive") {
        "OneDrive sincronizado"
    } else if low.contains("sharepoint") {
        "SharePoint sincronizado"
    } else if low.starts_with("g:") || low.contains("unidades compartidas") {
        "Google Drive (G:)"
    } else {
        "Ruta local Windows"
    };
    let summary = if exists {
        format!("{} · Encontrado", sync_hint)
    } else {
        format!("{} · No existe en esta PC", sync_hint)
    };
    ParsedSourceInfo {
        provider: "local".to_string(),
        is_url: false,
        is_folder,
        resolved_id: String::new(),
        normalized_url: String::new(),
        local_exists: exists,
        summary,
    }
}

pub fn enrich_source_spec(spec: &mut SourceSpec) {
    spec.local_path = spec.local_path.trim().trim_matches('"').to_string();
    spec.remote_url = spec.remote_url.trim().trim_matches('"').to_string();

    if !spec.remote_url.is_empty() {
        let info = parse_source_input(&spec.remote_url);
        spec.detected_provider = info.provider;
        if !info.resolved_id.is_empty() {
            spec.resolved_id = info.resolved_id;
        }
        if !info.normalized_url.is_empty() {
            spec.remote_url = info.normalized_url;
        }
    } else if !spec.local_path.is_empty() {
        spec.detected_provider = "local".to_string();
        spec.resolved_id.clear();
    } else {
        spec.detected_provider = "auto".to_string();
        spec.resolved_id.clear();
    }
}

pub fn extract_google_drive_id(url_str: &str) -> Option<String> {
    // /file/d/<ID>/... o /spreadsheets/d/<ID>/...
    for marker in ["/file/d/", "/spreadsheets/d/", "/document/d/", "/folders/"] {
        if let Some(pos) = url_str.find(marker) {
            let rest = &url_str[pos + marker.len()..];
            let id: String = rest
                .chars()
                .take_while(|c| c.is_ascii_alphanumeric() || *c == '_' || *c == '-')
                .collect();
            if id.len() >= 10 {
                return Some(id);
            }
        }
    }
    // ?id=<ID> o &id=<ID>
    extract_query_param(url_str, "id")
}

fn extract_query_param(url_str: &str, key_lower: &str) -> Option<String> {
    let parsed = url::Url::parse(url_str).ok()?;
    for (k, v) in parsed.query_pairs() {
        if k.to_lowercase() == key_lower && !v.trim().is_empty() {
            return Some(v.trim().to_string());
        }
    }
    None
}

/// Codifica una URL de SharePoint/OneDrive al formato `u!<base64url_no_pad>` requerido por
/// `GET/PUT https://graph.microsoft.com/v1.0/shares/{encoded}/driveItem/content`.
pub fn encode_graph_share_token(share_url: &str) -> String {
    use base64::Engine as _;
    let b64 = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(share_url.trim().as_bytes());
    format!("u!{}", b64)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_parse_google_drive_urls_and_sharepoint() {
        let f = parse_source_input("https://drive.google.com/file/d/173-yuVFnwshv-2QTCAZTGmVv3vB8nwIe/view?usp=sharing");
        assert_eq!(f.provider, "google_drive");
        assert_eq!(f.resolved_id, "173-yuVFnwshv-2QTCAZTGmVv3vB8nwIe");
        assert!(!f.is_folder);

        let d = parse_source_input("https://drive.google.com/drive/folders/1AbCdEfGhIjKlMnOpQrStUvWx?usp=drive_link");
        assert_eq!(d.provider, "google_drive");
        assert_eq!(d.resolved_id, "1AbCdEfGhIjKlMnOpQrStUvWx");
        assert!(d.is_folder);

        let sp = parse_source_input("https://acpagro.sharepoint.com/:x:/s/Proyecciones/EXyZ123");
        assert_eq!(sp.provider, "sharepoint");
        assert!(sp.resolved_id.starts_with("u!"));

        let od = parse_source_input(DEFAULT_ONEDRIVE_PROG_URL);
        assert_eq!(od.provider, "onedrive");
    }
}
