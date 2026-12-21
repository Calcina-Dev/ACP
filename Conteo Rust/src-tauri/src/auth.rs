use anyhow::{anyhow, Context, Result};
use base64::Engine as _;
use rand::RngCore;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::fs;
use std::io::{Read, Write};
use std::net::TcpListener;
use std::path::PathBuf;
use std::time::Duration;

use crate::config::{config_dir_path, MicrosoftAuthConfig};

const GRAPH_SCOPES: &str = "openid profile email offline_access User.Read";

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MsSession {
    pub access_token: String,
    pub refresh_token: Option<String>,
    pub expires_at_unix: i64,
    pub user_name: String,
    pub user_email: String,
    pub tenant_id: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct AuthStatusPayload {
    pub auth_enabled: bool,
    pub authenticated: bool,
    pub user_name: String,
    pub user_email: String,
    pub expires_in_secs: i64,
    pub allowed_domain: String,
}

impl MsSession {
    pub fn is_valid(&self) -> bool {
        let now = chrono::Utc::now().timestamp();
        !self.access_token.is_empty() && self.expires_at_unix > now + 60
    }

    pub fn to_status(&self, cfg: &MicrosoftAuthConfig) -> AuthStatusPayload {
        let now = chrono::Utc::now().timestamp();
        AuthStatusPayload {
            auth_enabled: cfg.enabled,
            authenticated: self.is_valid(),
            user_name: self.user_name.clone(),
            user_email: self.user_email.clone(),
            expires_in_secs: (self.expires_at_unix - now).max(0),
            allowed_domain: cfg.allowed_domain.clone(),
        }
    }
}

fn session_file_path() -> PathBuf {
    config_dir_path().join("ms_session.json")
}

pub fn load_saved_session() -> Option<MsSession> {
    let p = session_file_path();
    let txt = fs::read_to_string(p).ok()?;
    serde_json::from_str::<MsSession>(&txt).ok()
}

pub fn save_session(s: &MsSession) -> Result<()> {
    let dir = config_dir_path();
    fs::create_dir_all(&dir)?;
    let p = session_file_path();
    fs::write(p, serde_json::to_string_pretty(s)?)?;
    Ok(())
}

pub fn clear_saved_session() {
    let _ = fs::remove_file(session_file_path());
}

fn generate_pkce() -> (String, String, String) {
    let mut verifier_bytes = [0u8; 48];
    let mut state_bytes = [0u8; 24];
    rand::thread_rng().fill_bytes(&mut verifier_bytes);
    rand::thread_rng().fill_bytes(&mut state_bytes);

    let verifier = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(verifier_bytes);
    let state = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(state_bytes);

    let mut hasher = Sha256::new();
    hasher.update(verifier.as_bytes());
    let digest = hasher.finalize();
    let challenge = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(digest);

    (verifier, challenge, state)
}

#[derive(Debug, Deserialize)]
struct TokenResponse {
    access_token: String,
    refresh_token: Option<String>,
    expires_in: Option<i64>,
}

#[derive(Debug, Deserialize)]
struct GraphMeResponse {
    #[serde(rename = "displayName")]
    display_name: Option<String>,
    mail: Option<String>,
    #[serde(rename = "userPrincipalName")]
    user_principal_name: Option<String>,
}

fn fetch_graph_profile(access_token: &str, allowed_domain: &str) -> Result<(String, String)> {
    let client = reqwest::blocking::Client::builder()
        .timeout(Duration::from_secs(20))
        .build()?;
    let resp = client
        .get("https://graph.microsoft.com/v1.0/me")
        .bearer_auth(access_token)
        .send()
        .context("Error consultando perfil de Microsoft Graph (/v1.0/me)")?;
    if !resp.status().is_success() {
        let st = resp.status();
        let body = resp.text().unwrap_or_default();
        return Err(anyhow!("Microsoft Graph /me HTTP {}: {}", st, body));
    }
    let me: GraphMeResponse = resp.json()?;
    let email = me
        .mail
        .filter(|s| !s.trim().is_empty())
        .or(me.user_principal_name)
        .unwrap_or_default()
        .trim()
        .to_lowercase();
    let name = me.display_name.unwrap_or_else(|| email.clone());

    let dom = allowed_domain.trim().to_lowercase();
    if !dom.is_empty() && !email.ends_with(&format!("@{}", dom)) {
        return Err(anyhow!(
            "Acceso denegado: la cuenta '{}' no pertenece al dominio corporativo @{}.",
            email,
            dom
        ));
    }
    Ok((name, email))
}

/// Intenta renovar silenciosamente la sesión Microsoft guardada usando `refresh_token`.
pub fn try_refresh_session(cfg: &MicrosoftAuthConfig, prev: &MsSession) -> Result<MsSession> {
    let Some(ref rt) = prev.refresh_token else {
        return Err(anyhow!("No hay refresh_token guardado."));
    };
    let token_url = format!(
        "https://login.microsoftonline.com/{}/oauth2/v2.0/token",
        cfg.tenant_id.trim()
    );
    let client = reqwest::blocking::Client::builder()
        .timeout(Duration::from_secs(25))
        .build()?;
    let resp = client
        .post(&token_url)
        .form(&[
            ("client_id", cfg.client_id.trim()),
            ("grant_type", "refresh_token"),
            ("refresh_token", rt.as_str()),
            ("scope", GRAPH_SCOPES),
        ])
        .send()
        .context("Error renovando token con Microsoft Entra ID")?;
    if !resp.status().is_success() {
        let st = resp.status();
        let txt = resp.text().unwrap_or_default();
        return Err(anyhow!("Renovación Microsoft HTTP {}: {}", st, txt));
    }
    let tr: TokenResponse = resp.json()?;
    let (name, email) = fetch_graph_profile(&tr.access_token, &cfg.allowed_domain)?;
    let now = chrono::Utc::now().timestamp();
    let sess = MsSession {
        access_token: tr.access_token,
        refresh_token: tr.refresh_token.or_else(|| prev.refresh_token.clone()),
        expires_at_unix: now + tr.expires_in.unwrap_or(3600),
        user_name: name,
        user_email: email,
        tenant_id: cfg.tenant_id.clone(),
    };
    save_session(&sess)?;
    Ok(sess)
}

/// Ejecuta el flujo interactivo OAuth2 + PKCE de Microsoft Entra ID en navegador del sistema
/// escuchando en `http://localhost:<puerto_efimero>`.
pub fn login_microsoft_interactive(cfg: &MicrosoftAuthConfig) -> Result<MsSession> {
    if cfg.tenant_id.trim().is_empty() || cfg.client_id.trim().is_empty() {
        return Err(anyhow!(
            "Faltan Tenant ID o Client ID en la configuración de Microsoft."
        ));
    }

    let listener = TcpListener::bind("127.0.0.1:0")
        .context("No se pudo abrir puerto local para callback OAuth2")?;
    let port = listener.local_addr()?.port();
    listener.set_nonblocking(true)?;

    let redirect_uri = format!("http://localhost:{}", port);
    let (verifier, challenge, expected_state) = generate_pkce();

    let mut auth_url = url::Url::parse(&format!(
        "https://login.microsoftonline.com/{}/oauth2/v2.0/authorize",
        cfg.tenant_id.trim()
    ))?;
    auth_url
        .query_pairs_mut()
        .append_pair("client_id", cfg.client_id.trim())
        .append_pair("response_type", "code")
        .append_pair("redirect_uri", &redirect_uri)
        .append_pair("response_mode", "query")
        .append_pair("scope", GRAPH_SCOPES)
        .append_pair("code_challenge", &challenge)
        .append_pair("code_challenge_method", "S256")
        .append_pair("state", &expected_state)
        .append_pair("prompt", "select_account");

    open::that(auth_url.as_str())
        .context("No se pudo abrir el navegador del sistema para iniciar sesión con Microsoft")?;

    // Esperar callback hasta 180 segundos
    let deadline = std::time::Instant::now() + Duration::from_secs(180);
    let mut code_opt: Option<String> = None;
    let mut err_opt: Option<String> = None;

    while std::time::Instant::now() < deadline {
        match listener.accept() {
            Ok((mut stream, _)) => {
                let _ = stream.set_read_timeout(Some(Duration::from_secs(5)));
                let mut buf = [0u8; 8192];
                let n = stream.read(&mut buf).unwrap_or(0);
                let req_str = String::from_utf8_lossy(&buf[..n]);
                let first_line = req_str.lines().next().unwrap_or("");
                let path_part = first_line.split_whitespace().nth(1).unwrap_or("/");

                let full_cb = format!("http://localhost:{}{}", port, path_part);
                let mut got_state = String::new();
                if let Ok(parsed) = url::Url::parse(&full_cb) {
                    for (k, v) in parsed.query_pairs() {
                        match k.as_ref() {
                            "code" => code_opt = Some(v.to_string()),
                            "state" => got_state = v.to_string(),
                            "error_description" => err_opt = Some(v.to_string()),
                            "error" if err_opt.is_none() => err_opt = Some(v.to_string()),
                            _ => {}
                        }
                    }
                }

                let ok_html = if code_opt.is_some() && got_state == expected_state {
                    "<html><body style='font-family:Segoe UI,sans-serif;text-align:center;padding:48px;background:#f8fafc;color:#0f172a'>\
                     <h2 style='color:#059669'>&#10004; Sesión iniciada correctamente</h2>\
                     <p>Ya puedes cerrar esta pestaña y volver a <b>ACP Conteo Rust</b>.</p>\
                     <script>setTimeout(()=>window.close(), 1500);</script></body></html>"
                } else {
                    "<html><body style='font-family:Segoe UI,sans-serif;text-align:center;padding:48px;background:#f8fafc;color:#0f172a'>\
                     <h2 style='color:#dc2626'>&#10006; No se pudo completar el inicio de sesión</h2>\
                     <p>Revisa la ventana de <b>ACP Conteo Rust</b> para ver el detalle.</p></body></html>"
                };
                let http_resp = format!(
                    "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{}",
                    ok_html.len(),
                    ok_html
                );
                let _ = stream.write_all(http_resp.as_bytes());
                let _ = stream.flush();

                if code_opt.is_some() && got_state != expected_state {
                    return Err(anyhow!("Estado OAuth2 inválido (posible CSRF). Intenta nuevamente."));
                }
                break;
            }
            Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                std::thread::sleep(Duration::from_millis(120));
            }
            Err(e) => return Err(anyhow!("Error esperando respuesta de Microsoft: {}", e)),
        }
    }

    if let Some(err_msg) = err_opt {
        return Err(anyhow!("Microsoft rechazó el inicio de sesión: {}", err_msg));
    }
    let code = code_opt.ok_or_else(|| {
        anyhow!("Tiempo agotado esperando el inicio de sesión en el navegador (3 min).")
    })?;

    // Intercambiar authorization code + PKCE verifier por tokens
    let token_url = format!(
        "https://login.microsoftonline.com/{}/oauth2/v2.0/token",
        cfg.tenant_id.trim()
    );
    let client = reqwest::blocking::Client::builder()
        .timeout(Duration::from_secs(25))
        .build()?;
    let resp = client
        .post(&token_url)
        .form(&[
            ("client_id", cfg.client_id.trim()),
            ("grant_type", "authorization_code"),
            ("code", code.as_str()),
            ("redirect_uri", redirect_uri.as_str()),
            ("code_verifier", verifier.as_str()),
            ("scope", GRAPH_SCOPES),
        ])
        .send()
        .context("Error intercambiando código por token en Microsoft Entra ID")?;

    if !resp.status().is_success() {
        let st = resp.status();
        let txt = resp.text().unwrap_or_default();
        return Err(anyhow!("Error obteniendo token Microsoft HTTP {}: {}", st, txt));
    }

    let tr: TokenResponse = resp.json()?;
    let (name, email) = fetch_graph_profile(&tr.access_token, &cfg.allowed_domain)?;
    let now = chrono::Utc::now().timestamp();
    let sess = MsSession {
        access_token: tr.access_token,
        refresh_token: tr.refresh_token,
        expires_at_unix: now + tr.expires_in.unwrap_or(3600),
        user_name: name,
        user_email: email,
        tenant_id: cfg.tenant_id.clone(),
    };
    save_session(&sess)?;
    Ok(sess)
}
