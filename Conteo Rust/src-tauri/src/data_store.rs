use anyhow::{Context, Result};
use flate2::read::GzDecoder;
use flate2::write::GzEncoder;
use flate2::Compression;
use serde::de::DeserializeOwned;
use serde::Serialize;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::fs::{self, File};
use std::io::{BufReader, BufWriter};
use std::path::{Path, PathBuf};
use std::sync::{Arc, RwLock};

use crate::auth::{load_saved_session, MsSession};
use crate::config::{load_app_config, AppConfig};
use crate::engines::auditoria_f2::{calcular_baseline_dispersion_2026, UmbralEmpiricoRow};
use crate::io::prog_color_parser::leer_master_dni_desde_xlsx;
use crate::models::{
    BootPayload, CensoPlantaRango, ConteoBdRow, CosechableProgItem, DniInfo, FilterOptionsPayload,
    LoteInfo, MasterFilters, ProgramacionRow, ProgramacionesBundle, RegistroBorradoRow,
    RegistroErrorRow, TrabajadorOption, ValvulaCatalogo,
};
use crate::norm::{
    generar_clave_conteo_bd, homologar_codigo_mapa_acp, map_dia_a_num, modulo_sort_key,
    obtener_semana_en_curso_lima, obtener_texto_corte_auditoria,
};

pub fn resolve_data_dir() -> PathBuf {
    let candidates = [
        std::env::current_exe()
            .ok()
            .and_then(|p| p.parent().map(|d| d.join("data")))
            .unwrap_or_default(),
        std::env::current_exe()
            .ok()
            .and_then(|p| p.parent().and_then(|d| d.parent()).map(|d| d.join("data")))
            .unwrap_or_default(),
        PathBuf::from("data"),
        PathBuf::from("../data"),
        PathBuf::from(r"D:\ACP\Conteo Rust\data"),
    ];
    for c in candidates {
        if !c.as_os_str().is_empty() && c.is_dir() {
            return c;
        }
    }
    // En la PC de cualquier otro usuario, crear automáticamente la carpeta de datos en %LOCALAPPDATA%\ACP_Conteo_Rust\data
    let fallback = std::env::var_os("LOCALAPPDATA")
        .or_else(|| std::env::var_os("APPDATA"))
        .map(|base| PathBuf::from(base).join("ACP_Conteo_Rust").join("data"))
        .or_else(|| {
            std::env::current_exe()
                .ok()
                .and_then(|p| p.parent().map(|d| d.join("data")))
        })
        .unwrap_or_else(|| PathBuf::from("data"));
    let _ = fs::create_dir_all(&fallback);
    fallback
}

pub fn load_json_gz<T: DeserializeOwned>(path: &Path) -> Result<T> {
    let f = File::open(path).with_context(|| format!("No se pudo abrir {}", path.display()))?;
    let gz = GzDecoder::new(BufReader::new(f));
    let val = serde_json::from_reader(gz)
        .with_context(|| format!("Error deserializando JSON.gz {}", path.display()))?;
    Ok(val)
}

pub fn save_json_gz<T: Serialize>(path: &Path, val: &T) -> Result<()> {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }
    let tmp = path.with_extension("json.gz.tmp");
    {
        let f = File::create(&tmp)?;
        let gz = GzEncoder::new(BufWriter::new(f), Compression::fast());
        serde_json::to_writer(gz, val)?;
    }
    fs::rename(&tmp, path).or_else(|_| {
        fs::copy(&tmp, path)?;
        let _ = fs::remove_file(&tmp);
        Ok::<(), std::io::Error>(())
    })?;
    Ok(())
}

pub struct AppState {
    pub config: AppConfig,
    pub ms_session: Option<MsSession>,
    pub es_prod: bool,
    pub data_dir: PathBuf,
    pub bd_hist: Vec<ConteoBdRow>,
    pub lote_subido: Vec<ConteoBdRow>,
    pub lote_info: Option<LoteInfo>,
    pub prog_bundle: ProgramacionesBundle,
    pub registro_errores: Vec<RegistroErrorRow>,
    pub papelera_borrados: Vec<RegistroBorradoRow>,
    pub catalogo_valvulas: Vec<ValvulaCatalogo>,
    pub kmz_valvulas: HashMap<String, HashSet<String>>,
    pub censo_plantas: HashMap<(String, i32, i32, String), CensoPlantaRango>,
    pub cosechables_prog: Vec<CosechableProgItem>,
    pub master_dni: HashMap<String, DniInfo>,
    pub cambios_sin_volcar: usize,
    pub bd_prod_ref: Option<Vec<ConteoBdRow>>,
    pub next_row_id: usize,
    pub baseline_flores_cache: RwLock<Option<Arc<HashMap<String, UmbralEmpiricoRow>>>>,
    pub baseline_fases_cache: RwLock<Option<Arc<HashMap<String, UmbralEmpiricoRow>>>>,
}

impl AppState {
    pub fn load_initial() -> Self {
        let config = load_app_config();
        let env_override = std::env::var("CONTEO_ENV").ok();
        let env_val = env_override
            .filter(|s| !s.trim().is_empty())
            .unwrap_or_else(|| config.entorno_default.clone());
        let es_prod = matches!(env_val.trim().to_lowercase().as_str(), "produccion" | "prod");
        let data_dir = if !config.local_data_dir.trim().is_empty()
            && Path::new(config.local_data_dir.trim()).is_dir()
        {
            PathBuf::from(config.local_data_dir.trim())
        } else {
            resolve_data_dir()
        };
        let ms_session = load_saved_session();
        let mut st = Self {
            config,
            ms_session,
            es_prod,
            data_dir,
            bd_hist: Vec::new(),
            lote_subido: Vec::new(),
            lote_info: None,
            prog_bundle: ProgramacionesBundle::default(),
            registro_errores: Vec::new(),
            papelera_borrados: Vec::new(),
            catalogo_valvulas: Vec::new(),
            kmz_valvulas: HashMap::new(),
            censo_plantas: HashMap::new(),
            cosechables_prog: Vec::new(),
            master_dni: HashMap::new(),
            cambios_sin_volcar: 0,
            bd_prod_ref: None,
            next_row_id: 1,
            baseline_flores_cache: RwLock::new(None),
            baseline_fases_cache: RwLock::new(None),
        };
        st.reload_from_disk();
        st
    }

    pub fn reload_from_disk(&mut self) {
        let env_suf = if self.es_prod { "produccion" } else { "test" };
        let mut bd_hist: Vec<ConteoBdRow> =
            load_json_gz(&self.data_dir.join(format!("conteo_bd_{}.json.gz", env_suf)))
                .unwrap_or_default();
        let mut next_row_id = 1usize;
        for r in &mut bd_hist {
            r.row_id = Some(next_row_id);
            r.origen_lote = Some(false);
            next_row_id += 1;
        }
        self.bd_hist = bd_hist;
        self.next_row_id = next_row_id;
        self.prog_bundle =
            load_json_gz(&self.data_dir.join("programaciones_consolidadas.json.gz"))
                .unwrap_or_default();
        self.registro_errores =
            load_json_gz(&self.data_dir.join(format!("registro_errores_{}.json.gz", env_suf)))
                .unwrap_or_default();
        // Normalizar y deduplicar registros antiguos (ej. "Digitación" corregida junto a "Error de Digitación" sin corregir)
        let before_dedup = self.registro_errores.len();
        self.registro_errores = deduplicar_registro_errores(std::mem::take(&mut self.registro_errores));
        if self.registro_errores.len() != before_dedup {
            let _ = self.persist_errores();
        }
        self.papelera_borrados =
            load_json_gz(&self.data_dir.join(format!("papelera_borrados_{}.json.gz", env_suf)))
                .unwrap_or_default();
        self.catalogo_valvulas =
            load_json_gz(&self.data_dir.join("valvulas_normalizadas.json.gz")).unwrap_or_default();
        self.kmz_valvulas = Self::load_kmz_catalog(&self.data_dir, &self.catalogo_valvulas);
        self.censo_plantas = Self::load_censo_plantas(&self.data_dir);
        self.cosechables_prog = load_json_gz(
            &self
                .data_dir
                .join(format!("cosechables_prog_{}.json.gz", env_suf)),
        )
        .unwrap_or_default();
        let prog_od_path = self.data_dir.join("PROGRAMACIONES_SEMANA_ACTUAL.xlsx");
        let mut dni_map = leer_master_dni_desde_xlsx(&prog_od_path);
        // Paridad Conteo R (`app.R:3971-3984`): completar nombres faltantes desde `bd_hist`
        for r in &self.bd_hist {
            if let (Some(ref d), Some(ref n)) = (&r.dni, &r.nombres) {
                let dk = d.trim();
                let nv = n.trim();
                if !dk.is_empty()
                    && !nv.is_empty()
                    && nv != dk
                    && !nv.chars().all(|c| c.is_ascii_digit())
                    && !dni_map.contains_key(dk)
                {
                    dni_map.insert(
                        dk.to_string(),
                        DniInfo {
                            dni: dk.to_string(),
                            nombre_completo: nv.to_string(),
                            cargo: String::new(),
                            modulo_asignado: r.modulo.clone().unwrap_or_default(),
                            equipo: "No".to_string(),
                            tiene_equipo: false,
                        },
                    );
                }
            }
        }
        self.master_dni = dni_map;
        self.bd_prod_ref = None;
        self.invalidate_baselines();
    }

    pub fn persist_cosechables_prog(&self) -> Result<()> {
        let env_suf = if self.es_prod { "produccion" } else { "test" };
        save_json_gz(
            &self
                .data_dir
                .join(format!("cosechables_prog_{}.json.gz", env_suf)),
            &self.cosechables_prog,
        )
    }

    pub fn cosechables_prog_set(&self) -> HashSet<(i32, String, String, i32, i32, String)> {
        let mut set = HashSet::with_capacity(self.cosechables_prog.len());
        for it in &self.cosechables_prog {
            let dia_n = crate::norm::normalizar_dia_es(&it.dia)
                .unwrap_or(it.dia.trim())
                .to_string();
            let mod_n = crate::norm::normalizar_modulo_acp(&it.modulo, Some(it.turno));
            let var_k = crate::norm::normalizar_variedad_clave(&it.variedad);
            set.insert((it.semana, dia_n, mod_n, it.turno, it.valvula, var_k));
        }
        set
    }

    fn load_censo_plantas(
        data_dir: &Path,
    ) -> HashMap<(String, i32, i32, String), CensoPlantaRango> {
        let mut candidates: Vec<PathBuf> = vec![
            data_dir.join("censo_plantas_rango.json.gz"),
            PathBuf::from(r"D:\ACP\Conteo Rust\data\censo_plantas_rango.json.gz"),
            PathBuf::from(r"G:\Unidades compartidas\Compartido Proyecciones\3.- Arándano\Proyectos R\estado_apps\censo_plantas_rango.json.gz"),
        ];
        if let Some(up) = std::env::var_os("USERPROFILE") {
            let p = PathBuf::from(up)
                .join(r"OneDrive - AGRICOLA CERRO PRIETO S.A\Proyecciones Agrícolas ACP - General\3.- Arándano\Proyectos R\estado_apps\censo_plantas_rango.json.gz");
            candidates.push(p);
        }
        // Elegir el archivo más reciente entre los candidatos existentes
        let best = candidates
            .into_iter()
            .filter(|p| p.is_file())
            .max_by_key(|p| {
                fs::metadata(p)
                    .and_then(|m| m.modified())
                    .unwrap_or(std::time::SystemTime::UNIX_EPOCH)
            });

        let rows: Vec<CensoPlantaRango> = best
            .as_deref()
            .and_then(|p| load_json_gz::<Vec<CensoPlantaRango>>(p).ok())
            .filter(|v| !v.is_empty())
            .unwrap_or_else(|| {
                // Fallback embebido dentro del ejecutable para usuarios sin OneDrive ni Red G:
                static EMBEDDED: &[u8] = include_bytes!("../assets/censo_plantas_rango.json.gz");
                let gz = GzDecoder::new(EMBEDDED);
                serde_json::from_reader(gz).unwrap_or_default()
            });

        let mut map = HashMap::with_capacity(rows.len());
        for r in rows {
            let k = (
                crate::norm::normalizar_modulo_acp(&r.modulo, Some(r.turno)),
                r.turno,
                r.valvula,
                crate::norm::normalizar_variedad_clave(&r.variedad_clave),
            );
            map.insert(k, r);
        }
        map
    }

    fn load_kmz_catalog(
        data_dir: &Path,
        fallback_cat: &[ValvulaCatalogo],
    ) -> HashMap<String, HashSet<String>> {
        let mut map: HashMap<String, HashSet<String>> = HashMap::new();
        let candidates = [
            data_dir.parent().map(|p| p.join("ui").join("assets").join("kmz_wgs84.geojson")),
            Some(PathBuf::from(r"D:\ACP\Conteo Rust\ui\assets\kmz_wgs84.geojson")),
            Some(PathBuf::from(r"D:\ACP\conteo\www\kmz_wgs84.geojson")),
        ];
        for cand in candidates.into_iter().flatten() {
            if cand.is_file() {
                if let Ok(txt) = fs::read_to_string(&cand) {
                    if let Ok(val) = serde_json::from_str::<serde_json::Value>(&txt) {
                        if let Some(feats) = val.get("features").and_then(|f| f.as_array()) {
                            for f in feats {
                                let Some(p) = f.get("properties") else { continue };
                                if !p.get("es_valvula").and_then(|b| b.as_bool()).unwrap_or(false) {
                                    continue;
                                }
                                let cn = p
                                    .get("codigo_norm")
                                    .and_then(|s| s.as_str())
                                    .unwrap_or("")
                                    .trim()
                                    .to_uppercase();
                                if cn.is_empty() {
                                    continue;
                                }
                                let var = p
                                    .get("Variedad")
                                    .and_then(|s| s.as_str())
                                    .unwrap_or("")
                                    .trim()
                                    .to_uppercase();
                                let entry = map.entry(homologar_codigo_mapa_acp(&cn)).or_default();
                                if !var.is_empty() {
                                    entry.insert(var);
                                }
                            }
                        }
                    }
                }
                if !map.is_empty() {
                    return map;
                }
            }
        }
        // Fallback desde valvulas_normalizadas.json.gz
        for v in fallback_cat {
            if let (Some(ref m), Some(ref t), Some(ref val)) = (&v.modulo, &v.turno, &v.valvula) {
                let code = homologar_codigo_mapa_acp(&format!(
                    "M{}-T{}-V{}",
                    m.trim(),
                    t.trim(),
                    val.trim()
                ));
                let entry = map.entry(code).or_default();
                let var = v.variedad.clone().unwrap_or_default().trim().to_uppercase();
                if !var.is_empty() {
                    entry.insert(var);
                }
            }
        }
        map
    }

    pub fn ms_access_token(&self) -> Option<String> {
        self.ms_session
            .as_ref()
            .filter(|s| s.is_valid())
            .map(|s| s.access_token.clone())
    }

    pub fn invalidate_baselines(&self) {
        if let Ok(mut g) = self.baseline_flores_cache.write() {
            *g = None;
        }
        if let Ok(mut g) = self.baseline_fases_cache.write() {
            *g = None;
        }
    }

    pub fn get_baseline(&self, es_flores: bool) -> Arc<HashMap<String, UmbralEmpiricoRow>> {
        let lock = if es_flores {
            &self.baseline_flores_cache
        } else {
            &self.baseline_fases_cache
        };
        if let Ok(guard) = lock.read() {
            if let Some(ref cached) = *guard {
                return Arc::clone(cached);
            }
        }
        let computed = Arc::new(calcular_baseline_dispersion_2026(&self.bd_hist, es_flores));
        if let Ok(mut guard) = lock.write() {
            *guard = Some(Arc::clone(&computed));
        }
        computed
    }

    pub fn env_suffix(&self) -> &'static str {
        if self.es_prod { "produccion" } else { "test" }
    }

    pub fn persist_bd(&self) -> Result<()> {
        let p = self
            .data_dir
            .join(format!("conteo_bd_{}.json.gz", self.env_suffix()));
        save_json_gz(&p, &self.bd_hist)
    }

    pub fn persist_prog(&self) -> Result<()> {
        let p = self.data_dir.join("programaciones_consolidadas.json.gz");
        save_json_gz(&p, &self.prog_bundle)
    }

    pub fn persist_errores(&self) -> Result<()> {
        let p = self
            .data_dir
            .join(format!("registro_errores_{}.json.gz", self.env_suffix()));
        save_json_gz(&p, &self.registro_errores)
    }

    pub fn persist_papelera(&self) -> Result<()> {
        let p = self
            .data_dir
            .join(format!("papelera_borrados_{}.json.gz", self.env_suffix()));
        save_json_gz(&p, &self.papelera_borrados)
    }

    /// Combina histórico + lote subido (el lote sobrescribe claves coincidentes).
    pub fn dataset_activo(&self, solo_lote: bool) -> Vec<ConteoBdRow> {
        if solo_lote && !self.lote_subido.is_empty() {
            return self.lote_subido.clone();
        }
        if self.lote_subido.is_empty() {
            return self.bd_hist.clone();
        }
        let lote_keys: HashSet<String> = self
            .lote_subido
            .iter()
            .map(generar_clave_conteo_bd)
            .collect();
        let mut out: Vec<ConteoBdRow> = self
            .bd_hist
            .iter()
            .filter(|r| !lote_keys.contains(&generar_clave_conteo_bd(r)))
            .cloned()
            .collect();
        out.extend(self.lote_subido.iter().cloned());
        out
    }

    pub fn semanas_disponibles(&self) -> Vec<i32> {
        let mut sems = BTreeSet::new();
        sems.insert(obtener_semana_en_curso_lima());
        for p in &self.prog_bundle.data {
            if let Some(s) = p.semana_num {
                if (1..=53).contains(&s) {
                    sems.insert(s);
                }
            }
        }
        for r in &self.bd_hist {
            if let Some(s) = r.semana_num() {
                sems.insert(s);
            }
        }
        for r in &self.lote_subido {
            if let Some(s) = r.semana_num() {
                sems.insert(s);
            }
        }
        sems.into_iter().rev().collect()
    }

    pub fn boot_payload(&self) -> BootPayload {
        let sem_actual = obtener_semana_en_curso_lima();
        let sems = self.semanas_disponibles();
        // Seleccionar por defecto la semana más reciente que realmente tenga datos BD (o sem_actual si está vacío)
        let sem_con_datos = self
            .lote_subido
            .iter()
            .chain(self.bd_hist.iter())
            .filter_map(|r| r.semana_num())
            .max();
        let sem_default = sem_con_datos.unwrap_or_else(|| sems.first().copied().unwrap_or(sem_actual));
        let (texto_corte, texto_corte_corto) =
            obtener_texto_corte_auditoria(Some(sem_default), sem_actual);
        BootPayload {
            entorno: if self.es_prod {
                "PRODUCCIÓN".to_string()
            } else {
                "TEST".to_string()
            },
            es_prod: self.es_prod,
            is_configured: self.config.is_configured,
            version: env!("CARGO_PKG_VERSION").to_string(),
            tiene_drive_g: crate::io::sync::tiene_excel_local(&self.config, self.es_prod),
            semana_actual: sem_default,
            semanas_disponibles: sems,
            total_bd: self.bd_hist.len(),
            total_prog: self.prog_bundle.data.len(),
            total_errores_reg: self.registro_errores.len(),
            texto_corte,
            texto_corte_corto,
            lote_activo: self.lote_info.clone(),
        }
    }

    /// Filtra dataset BD según MasterFilters sin clonar todo `bd_hist` (solo clona filas coincidentes).
    pub fn filtrar_bd(&self, f: &MasterFilters) -> Vec<ConteoBdRow> {
        let solo_lote = f.solo_lote.unwrap_or(false);
        let dia_target = f.dia.as_deref().and_then(map_dia_a_num);
        let mod_target = f.modulo.as_deref().map(|s| s.trim().to_string()).filter(|s| !s.is_empty());
        let var_target = f.variedad.as_deref().map(crate::norm::normalizar_variedad_clave).filter(|s| !s.is_empty());
        let trab_target = f.trabajador.as_deref().map(|s| s.trim().to_string()).filter(|s| !s.is_empty());
        let lab_target = f.labor.as_deref().map(|s| s.trim().to_lowercase()).filter(|s| !s.is_empty());

        let matches_row = |r: &ConteoBdRow| -> bool {
            if let Some(s) = f.semana {
                if r.semana_num() != Some(s) {
                    return false;
                }
            }
            if let Some(d_num) = dia_target {
                let rd = r.dia.as_deref().and_then(map_dia_a_num);
                if rd != Some(d_num) {
                    return false;
                }
            }
            if let Some(ref m) = mod_target {
                if r.modulo_norm() != *m {
                    return false;
                }
            }
            if let Some(t) = f.turno {
                if r.turno != Some(t) {
                    return false;
                }
            }
            if let Some(v) = f.valvula {
                if r.valvula != Some(v) {
                    return false;
                }
            }
            if let Some(ref vr) = var_target {
                let rv = crate::norm::normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
                if rv != *vr {
                    return false;
                }
            }
            if let Some(ref tr) = trab_target {
                let dni = r.dni.as_deref().unwrap_or("");
                let nom = r.nombres.as_deref().unwrap_or("");
                if dni != tr && !nom.eq_ignore_ascii_case(tr) {
                    return false;
                }
            }
            if let Some(ref l) = lab_target {
                if !r.labor_norm().to_lowercase().contains(l) {
                    return false;
                }
            }
            true
        };

        if solo_lote && !self.lote_subido.is_empty() {
            return self
                .lote_subido
                .iter()
                .filter(|r| matches_row(r))
                .cloned()
                .collect();
        }
        if self.lote_subido.is_empty() {
            return self
                .bd_hist
                .iter()
                .filter(|r| matches_row(r))
                .cloned()
                .collect();
        }

        let lote_keys: HashSet<String> = self
            .lote_subido
            .iter()
            .map(generar_clave_conteo_bd)
            .collect();
        let mut out: Vec<ConteoBdRow> = self
            .bd_hist
            .iter()
            .filter(|r| matches_row(r) && !lote_keys.contains(&generar_clave_conteo_bd(r)))
            .cloned()
            .collect();
        out.extend(
            self.lote_subido
                .iter()
                .filter(|r| matches_row(r))
                .cloned(),
        );
        out
    }

    /// Filtra programaciones según MasterFilters.
    pub fn filtrar_prog(&self, f: &MasterFilters) -> Vec<ProgramacionRow> {
        let dia_target = f.dia.as_deref().and_then(map_dia_a_num);
        let mod_target = f.modulo.as_deref().map(|s| s.trim().to_string()).filter(|s| !s.is_empty());
        let var_target = f.variedad.as_deref().map(crate::norm::normalizar_variedad_clave).filter(|s| !s.is_empty());
        let trab_target = f.trabajador.as_deref().map(|s| s.trim().to_string()).filter(|s| !s.is_empty());
        let lab_target = f.labor.as_deref().map(|s| s.trim().to_lowercase()).filter(|s| !s.is_empty());

        self.prog_bundle
            .data
            .iter()
            .filter(|p| {
                if let Some(s) = f.semana {
                    if p.semana_num != Some(s) {
                        return false;
                    }
                }
                if let Some(d_num) = dia_target {
                    let pd = p.dia_programado.as_deref().and_then(map_dia_a_num);
                    if pd != Some(d_num) {
                        return false;
                    }
                }
                if let Some(ref m) = mod_target {
                    if p.modulo.as_deref().unwrap_or("") != m {
                        return false;
                    }
                }
                if let Some(t) = f.turno {
                    if p.turno != Some(t) {
                        return false;
                    }
                }
                if let Some(v) = f.valvula {
                    if p.valvula != Some(v) {
                        return false;
                    }
                }
                if let Some(ref vr) = var_target {
                    let pv = crate::norm::normalizar_variedad_clave(p.variedad.as_deref().unwrap_or(""));
                    if pv != *vr {
                        return false;
                    }
                }
                if let Some(ref tr) = trab_target {
                    let dni = p.dni_o_codigo.as_deref().unwrap_or("");
                    let nom = p.trabajador.as_deref().unwrap_or("");
                    if dni != tr && !nom.eq_ignore_ascii_case(tr) {
                        return false;
                    }
                }
                if let Some(ref l) = lab_target {
                    let pl = p.labor.as_deref().unwrap_or("").to_lowercase();
                    if !pl.contains(l) {
                        return false;
                    }
                }
                true
            })
            .cloned()
            .collect()
    }

    /// Calcula opciones en cascada para la barra de filtros maestros.
    pub fn filter_options(&self, semana: Option<i32>, modulo: Option<&str>, turno: Option<i32>) -> FilterOptionsPayload {
        let semanas = self.semanas_disponibles();
        let mod_sel = modulo.map(|s| s.trim()).filter(|s| !s.is_empty());

        let mut mod_set: HashSet<String> = HashSet::new();
        let mut trab_map: HashMap<String, String> = HashMap::new();
        let mut tur_set: BTreeSet<i32> = BTreeSet::new();
        let mut val_set: BTreeSet<i32> = BTreeSet::new();
        let mut var_set: BTreeSet<String> = BTreeSet::new();

        for p in &self.prog_bundle.data {
            if let Some(s) = semana {
                if p.semana_num != Some(s) {
                    continue;
                }
            }
            if let Some(ref m) = p.modulo {
                if !m.is_empty() {
                    mod_set.insert(m.clone());
                }
            }
            if let Some(ref dni) = p.dni_o_codigo {
                if !dni.is_empty() {
                    let nom = p.trabajador.as_deref().unwrap_or(dni);
                    trab_map
                        .entry(dni.clone())
                        .or_insert_with(|| format!("{} - {}", dni, nom));
                }
            }
            let mod_ok = mod_sel.map(|ms| p.modulo.as_deref() == Some(ms)).unwrap_or(true);
            if mod_ok {
                if let Some(t) = p.turno {
                    tur_set.insert(t);
                }
                let tur_ok = turno.map(|ts| p.turno == Some(ts)).unwrap_or(true);
                if tur_ok {
                    if let Some(v) = p.valvula {
                        val_set.insert(v);
                    }
                    if let Some(ref vr) = p.variedad {
                        let v_clean = vr.trim().to_uppercase();
                        if !v_clean.is_empty() {
                            var_set.insert(v_clean);
                        }
                    }
                }
            }
        }

        for r in self.bd_hist.iter().chain(self.lote_subido.iter()) {
            if let Some(s) = semana {
                if r.semana_num() != Some(s) {
                    continue;
                }
            }
            let mn = r.modulo_norm();
            if !mn.is_empty() {
                mod_set.insert(mn.clone());
            }
            if let Some(ref dni) = r.dni {
                let nom = r.nombres.as_deref().unwrap_or(dni);
                trab_map
                    .entry(dni.clone())
                    .or_insert_with(|| format!("{} - {}", dni, nom));
            }
            let mod_ok = mod_sel.map(|ms| mn == ms).unwrap_or(true);
            if mod_ok {
                if let Some(t) = r.turno {
                    tur_set.insert(t);
                }
                let tur_ok = turno.map(|ts| r.turno == Some(ts)).unwrap_or(true);
                if tur_ok {
                    if let Some(v) = r.valvula {
                        val_set.insert(v);
                    }
                    if let Some(ref vr) = r.variedad {
                        let v_clean = vr.trim().to_uppercase();
                        if !v_clean.is_empty() {
                            var_set.insert(v_clean);
                        }
                    }
                }
            }
        }

        let mut modulos: Vec<String> = mod_set.into_iter().collect();
        modulos.sort_by(|a, b| {
            let ka = modulo_sort_key(a);
            let kb = modulo_sort_key(b);
            ka.0.partial_cmp(&kb.0)
                .unwrap_or(std::cmp::Ordering::Equal)
                .then_with(|| ka.1.cmp(&kb.1))
        });

        let mut trabajadores: Vec<TrabajadorOption> = trab_map
            .into_iter()
            .map(|(value, label)| TrabajadorOption { value, label })
            .collect();
        trabajadores.sort_by(|a, b| a.label.cmp(&b.label));

        FilterOptionsPayload {
            semanas,
            modulos,
            trabajadores,
            turnos: tur_set.into_iter().collect(),
            valvulas: val_set.into_iter().collect(),
            variedades: var_set.into_iter().collect(),
        }
    }
}

pub type SharedState = RwLock<AppState>;

/// Normaliza categorías equivalentes ("Digitación" -> "Error de Digitación") y deduplica filas del mismo
/// `(semana, módulo, turno, válvula, punto, labor, dni, categoría)` priorizando siempre la fila corregida.
pub fn deduplicar_registro_errores(rows: Vec<RegistroErrorRow>) -> Vec<RegistroErrorRow> {
    let mut order: Vec<String> = Vec::with_capacity(rows.len());
    let mut map: HashMap<String, RegistroErrorRow> = HashMap::with_capacity(rows.len());

    for mut r in rows {
        if r.categoria_error.trim().eq_ignore_ascii_case("digitación")
            || r.categoria_error.trim().eq_ignore_ascii_case("digitacion")
        {
            r.categoria_error = "Error de Digitación".to_string();
        }
        let lab_k = if r.labor.to_lowercase().contains("flor") { "FL" } else { "FA" };
        let key = format!(
            "{}|{}|{}|{}|{}|{}|{}|{}",
            r.semana_num.unwrap_or(0),
            r.modulo.trim(),
            r.turno.unwrap_or(0),
            r.valvula.unwrap_or(0),
            r.punto.unwrap_or(0),
            lab_k,
            r.dni.trim(),
            r.categoria_error.trim().to_lowercase()
        );
        let es_corr = r.estado_error.to_lowercase().contains("corregido")
            || !r.valores_corregidos.trim().is_empty();
        if let Some(existing) = map.get_mut(&key) {
            let ex_corr = existing.estado_error.to_lowercase().contains("corregido")
                || !existing.valores_corregidos.trim().is_empty();
            if es_corr && !ex_corr {
                *existing = r;
            } else if es_corr && ex_corr && r.fecha_hora_registro >= existing.fecha_hora_registro {
                *existing = r;
            }
        } else {
            order.push(key.clone());
            map.insert(key, r);
        }
    }

    let deduped: Vec<RegistroErrorRow> = order.into_iter().filter_map(|k| map.remove(&k)).collect();

    // Si en una válvula `(semana, módulo, turno, válvula, labor)` ya existe al menos un punto
    // de `Error de Digitación` corregido (`Corregido en auditoría`), retirar los puntos pares
    // NO editados (`Detectado originalmente`) de esa misma válvula para cobrar solo el punto realmente malo.
    let valvs_dig_corregidas: HashSet<(i32, String, i32, i32, &'static str)> = deduped
        .iter()
        .filter(|r| {
            r.categoria_error.to_lowercase().contains("digitaci")
                && (r.estado_error.to_lowercase().contains("corregido")
                    || !r.valores_corregidos.trim().is_empty())
        })
        .map(|r| {
            let lk = if r.labor.to_lowercase().contains("flor") { "FL" } else { "FA" };
            (
                r.semana_num.unwrap_or(0),
                r.modulo.trim().to_string(),
                r.turno.unwrap_or(0),
                r.valvula.unwrap_or(0),
                lk,
            )
        })
        .collect();

    if valvs_dig_corregidas.is_empty() {
        return deduped;
    }

    deduped
        .into_iter()
        .filter(|r| {
            if !r.categoria_error.to_lowercase().contains("digitaci") {
                return true;
            }
            let es_corr = r.estado_error.to_lowercase().contains("corregido")
                || !r.valores_corregidos.trim().is_empty();
            if es_corr {
                return true;
            }
            let lk = if r.labor.to_lowercase().contains("flor") { "FL" } else { "FA" };
            let vk = (
                r.semana_num.unwrap_or(0),
                r.modulo.trim().to_string(),
                r.turno.unwrap_or(0),
                r.valvula.unwrap_or(0),
                lk,
            );
            !valvs_dig_corregidas.contains(&vk)
        })
        .collect()
}
