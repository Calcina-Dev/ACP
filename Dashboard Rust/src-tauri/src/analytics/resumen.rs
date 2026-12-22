use crate::models::*;
use serde_json::json;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::time::Instant;

pub const DIAS_ORDEN: [&str; 6] = [
    "Lunes",
    "Martes",
    "Miércoles",
    "Jueves",
    "Viernes",
    "Sábado",
];

pub fn color_dia(dia: &str) -> &'static str {
    match dia {
        "Lunes" => "#EF4444",
        "Martes" => "#0EA5E9",
        "Miércoles" => "#F97316",
        "Jueves" => "#EAB308",
        "Viernes" => "#22C55E",
        "Sábado" => "#A855F7",
        _ => "#CBD5E1",
    }
}

pub fn normalizar_dia_sem(s: Option<&str>) -> Option<&'static str> {
    let raw = s?.trim().to_lowercase();
    if raw.starts_with("lun") {
        Some("Lunes")
    } else if raw.starts_with("mar") {
        Some("Martes")
    } else if raw.starts_with("mie") || raw.starts_with("mié") {
        Some("Miércoles")
    } else if raw.starts_with("jue") {
        Some("Jueves")
    } else if raw.starts_with("vie") {
        Some("Viernes")
    } else if raw.starts_with("sab") || raw.starts_with("sáb") {
        Some("Sábado")
    } else {
        None
    }
}

pub fn dia_index(dia: &str) -> Option<usize> {
    DIAS_ORDEN.iter().position(|&d| d == dia)
}

pub fn orden_semana_campana(sem: i32) -> i32 {
    if sem >= 20 {
        sem - 20
    } else {
        sem + 34
    }
}

pub fn etiqueta_programa_comercial(p: &str) -> String {
    let low = p.to_lowercase();
    if low.contains("vivero") || low.contains("test block") {
        "Test Block / Vivero".to_string()
    } else if let Some(rest) = p.strip_prefix("Kg ").or_else(|| p.strip_prefix("kg ")) {
        rest.trim().to_string()
    } else {
        p.trim().to_string()
    }
}

pub fn modulo_sort_key(m: &str) -> (u8, i32, i32, String) {
    let parts: Vec<&str> = m.split('.').collect();
    if let Ok(major) = parts[0].parse::<i32>() {
        let minor = parts.get(1).and_then(|s| s.parse::<i32>().ok()).unwrap_or(0);
        (0, major, minor, m.to_string())
    } else {
        (1, 9999, 0, m.to_string())
    }
}

pub fn fmt_num(v: f64, dec: usize) -> String {
    if !v.is_finite() {
        return "—".to_string();
    }
    let s = format!("{:.*}", dec, v);
    let mut parts = s.split('.');
    let int_part = parts.next().unwrap_or("0");
    let dec_part = parts.next();
    let neg = int_part.starts_with('-');
    let digits = if neg { &int_part[1..] } else { int_part };
    let mut out = String::new();
    for (i, ch) in digits.chars().rev().enumerate() {
        if i > 0 && i % 3 == 0 {
            out.push(',');
        }
        out.push(ch);
    }
    let formatted_int: String = out.chars().rev().collect();
    match dec_part {
        Some(d) => format!("{}{}.{}", if neg { "-" } else { "" }, formatted_int, d),
        None => format!("{}{}", if neg { "-" } else { "" }, formatted_int),
    }
}

fn match_opt(list: &[String], val: &Option<String>) -> bool {
    if list.is_empty() {
        return true;
    }
    val.as_ref().map(|v| list.iter().any(|x| x == v)).unwrap_or(false)
}

fn match_row(
    f: &FilterState,
    prog: &Option<String>,
    modu: &Option<String>,
    tur: &Option<String>,
    valv: &Option<String>,
    var: &Option<String>,
) -> bool {
    match_opt(&f.programas, prog)
        && match_opt(&f.modulos, modu)
        && match_opt(&f.turnos, tur)
        && match_opt(&f.valvulas, valv)
        && match_opt(&f.variedades, var)
}

pub fn compute_cascade_options(bundle: &DashboardBundle, f: &FilterState) -> CascadeOptions {
    let mut programas_set: BTreeSet<String> = BTreeSet::new();
    let mut modulos_set: BTreeSet<String> = BTreeSet::new();
    let mut turnos_set: BTreeSet<String> = BTreeSet::new();
    let mut valvulas_set: BTreeSet<String> = BTreeSet::new();
    let mut variedades_set: BTreeSet<String> = BTreeSet::new();

    for r in &bundle.catalogo {
        if let Some(p) = &r.programa {
            if !p.is_empty() {
                programas_set.insert(p.clone());
            }
        }
        if match_opt(&f.programas, &r.programa) {
            if let Some(m) = &r.modulo {
                if !m.is_empty() {
                    modulos_set.insert(m.clone());
                }
            }
        }
        if match_opt(&f.programas, &r.programa) && match_opt(&f.modulos, &r.modulo) {
            if let Some(t) = &r.turno {
                if !t.is_empty() {
                    turnos_set.insert(t.clone());
                }
            }
        }
        if match_opt(&f.programas, &r.programa)
            && match_opt(&f.modulos, &r.modulo)
            && match_opt(&f.turnos, &r.turno)
        {
            if let Some(v) = &r.codigo_norm {
                if !v.is_empty() {
                    valvulas_set.insert(v.clone());
                }
            }
            if let Some(va) = &r.variedad {
                if !va.is_empty() {
                    variedades_set.insert(va.clone());
                }
            }
        }
    }

    let mut unique_all: HashSet<String> = HashSet::new();
    let mut unique_active: HashMap<String, f64> = HashMap::new();
    for m in &bundle.kmz_meta {
        if !m.es_valvula {
            continue;
        }
        if let Some(c) = &m.codigo_norm {
            unique_all.insert(c.clone());
            if match_row(f, &m.programa, &m.modulo, &m.turno, &m.codigo_norm, &m.variedad) {
                unique_active.entry(c.clone()).or_insert(m.area_ha.unwrap_or(0.0));
            }
        }
    }

    let mut modulos: Vec<String> = modulos_set.into_iter().collect();
    modulos.sort_by_key(|m| modulo_sort_key(m));

    let mut turnos: Vec<String> = turnos_set.into_iter().collect();
    turnos.sort_by_key(|t| (t.parse::<i32>().unwrap_or(9999), t.clone()));

    let programas: Vec<ChoiceItem> = programas_set
        .into_iter()
        .map(|p| ChoiceItem {
            label: etiqueta_programa_comercial(&p),
            value: p,
        })
        .collect();

    CascadeOptions {
        programas,
        modulos,
        turnos,
        valvulas: valvulas_set.into_iter().collect(),
        variedades: variedades_set.into_iter().collect(),
        valvulas_activas: unique_active.len(),
        total_valvulas: unique_all.len(),
        ha_activas: unique_active.values().sum(),
    }
}

fn parse_hex(hex: &str) -> (f64, f64, f64) {
    let h = hex.trim_start_matches('#');
    if h.len() != 6 {
        return (203.0, 213.0, 225.0);
    }
    let r = u8::from_str_radix(&h[0..2], 16).unwrap_or(203) as f64;
    let g = u8::from_str_radix(&h[2..4], 16).unwrap_or(213) as f64;
    let b = u8::from_str_radix(&h[4..6], 16).unwrap_or(225) as f64;
    (r, g, b)
}

fn interp_palette(palette: &str, val: f64, vmin: f64, vmax: f64) -> String {
    if !val.is_finite() {
        return "#CBD5E1".to_string();
    }
    let stops = match palette {
        "emerald" => ("#ECFDF5", "#34D399", "#065F46"),
        "blue" => ("#EFF6FF", "#60A5FA", "#1E3A8A"),
        "amber" => ("#FFFBEB", "#FBBF24", "#92400E"),
        "thermal" => ("#2563EB", "#FDE68A", "#DC2626"),
        "violet" => ("#F5F3FF", "#A78BFA", "#4C1D95"),
        _ => ("#ECFDF5", "#34D399", "#065F46"),
    };
    let span = (vmax - vmin).max(1e-6);
    let t = ((val - vmin) / span).clamp(0.0, 1.0);
    let (c0, c1, local_t) = if t <= 0.5 {
        (parse_hex(stops.0), parse_hex(stops.1), t * 2.0)
    } else {
        (parse_hex(stops.1), parse_hex(stops.2), (t - 0.5) * 2.0)
    };
    let r = (c0.0 + (c1.0 - c0.0) * local_t).round() as u8;
    let g = (c0.1 + (c1.1 - c0.1) * local_t).round() as u8;
    let b = (c0.2 + (c1.2 - c0.2) * local_t).round() as u8;
    format!("#{:02X}{:02X}{:02X}", r, g, b)
}

fn parse_cells_10(cells_str: Option<&str>, fallback_dia: Option<&str>) -> Vec<String> {
    if let Some(cs) = cells_str {
        let parts: Vec<String> = cs
            .split(',')
            .map(|s| s.trim().to_string())
            .filter(|s| !s.is_empty())
            .collect();
        if !parts.is_empty() {
            let mut out = vec![String::new(); 10];
            for (i, p) in parts.into_iter().take(10).enumerate() {
                if let Some(d) = normalizar_dia_sem(Some(&p)) {
                    out[i] = d.to_string();
                } else if p != "0" && p.to_lowercase() != "none" && p != "-" {
                    out[i] = p;
                }
            }
            return out;
        }
    }
    if let Some(d) = fallback_dia {
        vec![d.to_string(); 10]
    } else {
        vec![String::new(); 10]
    }
}

fn combinar_cells_proy(
    real_cells: Option<&Vec<String>>,
    dias_p: &[(String, f64)],
    area_ha: f64,
) -> Vec<String> {
    let mut cells = real_cells.cloned().unwrap_or_else(|| vec![String::new(); 10]);
    if cells.len() < 10 {
        cells.resize(10, String::new());
    }
    let area = if area_ha > 0.0 { area_ha } else { 1.0 };
    for (dia, ha_d) in dias_p {
        let n_add = (((*ha_d / area) * 10.0).round() as usize).clamp(1, 10);
        let mut added = 0;
        for slot in cells.iter_mut() {
            if slot.is_empty() {
                *slot = dia.clone();
                added += 1;
                if added >= n_add {
                    break;
                }
            }
        }
    }
    cells
}

fn resumen_cells_txt(cells: &[String]) -> String {
    let mut counts: BTreeMap<usize, (&str, usize)> = BTreeMap::new();
    for c in cells {
        if let Some(d) = normalizar_dia_sem(Some(c)) {
            let idx = dia_index(d).unwrap_or(9);
            let e = counts.entry(idx).or_insert((d, 0));
            e.1 += 1;
        }
    }
    counts
        .values()
        .map(|(d, n)| format!("{} {}%", d, n * 10))
        .collect::<Vec<_>>()
        .join(" + ")
}

fn norm_ts_key(s: &str) -> String {
    let t = s.trim().replace(' ', "T");
    t.split('.').next().unwrap_or(&t).to_string()
}

fn format_short_fecha(s: &str) -> String {
    // "2026-12-14T11:30:00" or "2026-12-14 11:30:00" -> "14/12 11:30"
    let t = s.trim();
    if t.len() >= 16 && (t.as_bytes()[10] == b'T' || t.as_bytes()[10] == b' ') {
        let d = &t[8..10];
        let m = &t[5..7];
        let hm = &t[11..16];
        format!("{}/{} {}", d, m, hm)
    } else {
        t.to_string()
    }
}

fn compute_escenarios_semana(
    bundle: &DashboardBundle,
    f: &FilterState,
    sem: i32,
    kg_proy_sem: f64,
) -> Vec<EscenarioItem> {
    let mut kg_dias = [0.0_f64; 6];
    let mut kg_sap_tot = 0.0_f64;
    for r in &bundle.conciliacion {
        if r.campana == Some(2026)
            && r.semana == Some(sem)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            kg_dias[0] += r.kg_lun.unwrap_or(0.0);
            kg_dias[1] += r.kg_mar.unwrap_or(0.0);
            kg_dias[2] += r.kg_mie.unwrap_or(0.0);
            kg_dias[3] += r.kg_jue.unwrap_or(0.0);
            kg_dias[4] += r.kg_vie.unwrap_or(0.0);
            kg_dias[5] += r.kg_sab.unwrap_or(0.0);
            kg_sap_tot += r.kg_sap.unwrap_or(0.0);
        }
    }

    struct EscAgg {
        nombre: String,
        fecha: String,
        primer_dia_idx: Option<usize>,
        min_dia_idx: Option<usize>,
        kg_pend: f64,
    }

    let mut map: HashMap<String, EscAgg> = HashMap::new();
    for r in &bundle.ajustes_ediciones {
        if r.campana != Some(2026) || r.semana != Some(sem) {
            continue;
        }
        if !match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad) {
            continue;
        }
        let Some(eid) = r.escenario_id.clone() else { continue };
        let nombre = r.escenario_nombre.clone().unwrap_or_else(|| eid.clone());
        let fecha = norm_ts_key(r.fecha_ajuste_esc.as_deref().unwrap_or_default());
        let d_desde = normalizar_dia_sem(r.dia_desde_esc.as_deref()).and_then(dia_index);
        let d_asig = normalizar_dia_sem(r.dia_asignado.as_deref()).and_then(dia_index);

        let entry = map.entry(eid).or_insert(EscAgg {
            nombre,
            fecha: fecha.clone(),
            primer_dia_idx: d_desde,
            min_dia_idx: d_asig,
            kg_pend: 0.0,
        });
        if fecha > entry.fecha {
            entry.fecha = fecha;
        }
        if entry.primer_dia_idx.is_none() {
            entry.primer_dia_idx = d_desde;
        }
        if let Some(di) = d_asig {
            entry.min_dia_idx = Some(entry.min_dia_idx.map_or(di, |cur| cur.min(di)));
        }
        entry.kg_pend += r.kg_editado.unwrap_or(0.0);
    }

    let esc_con_valvulas: HashSet<String> = bundle
        .ajustes_valvula
        .iter()
        .filter(|r| r.campana == Some(2026) && r.semana == Some(sem))
        .filter_map(|r| r.escenario_id.clone())
        .collect();

    let sum_kg_dias: f64 = kg_dias.iter().sum();

    let mut out_with_ts: Vec<(String, EscenarioItem)> = map
        .into_iter()
        .map(|(eid, agg)| {
            let p_idx = agg.primer_dia_idx.or(agg.min_dia_idx).unwrap_or(0);
            let mut kg_prev: f64 = (0..p_idx).map(|i| kg_dias[i]).sum();
            if sum_kg_dias == 0.0 && p_idx > 0 {
                kg_prev = kg_sap_tot;
            }
            let total = kg_prev + agg.kg_pend;
            let delta = if kg_proy_sem > 0.0 {
                Some(((total - kg_proy_sem) / kg_proy_sem) * 100.0)
            } else {
                None
            };
            let delta_real = if kg_sap_tot > 0.0 {
                Some(((total - kg_sap_tot) / kg_sap_tot) * 100.0)
            } else {
                None
            };
            let tiene_valvulas = esc_con_valvulas.contains(&eid);
            let dia_desde = DIAS_ORDEN.get(p_idx).map(|s| (*s).to_string());
            (
                agg.fecha.clone(),
                EscenarioItem {
                    escenario_id: eid,
                    escenario_nombre: agg.nombre,
                    fecha: format_short_fecha(&agg.fecha),
                    dia_desde,
                    tiene_valvulas,
                    total_ajustado_kg: total,
                    kg_pendiente: agg.kg_pend,
                    delta_vs_proy_pct: delta,
                    delta_vs_real_pct: delta_real,
                },
            )
        })
        .collect();

    out_with_ts.sort_by(|a, b| b.0.cmp(&a.0));
    out_with_ts.into_iter().map(|(_, item)| item).collect()
}

pub fn compute_resumen_view(bundle: &DashboardBundle, req: &ResumenRequest) -> ResumenViewResponse {
    let t0 = Instant::now();
    let f = &req.filters;
    let sem = f.semana.or(bundle.meta.semana_actual).unwrap_or(1);
    let capa = req.capa.as_str();
    let modo_ruta = req.modo_ruta.as_str();
    let pasada = if req.pasada == 2 { 2 } else { 1 };
    let pas_lbl = if pasada == 2 { "2ª Pasada" } else { "1ª Pasada" };

    // 1. Válvulas activas según filtros
    let mut ids_activos: HashSet<String> = HashSet::new();
    let mut ha_total_map: HashMap<String, f64> = HashMap::new();
    let mut area_por_cod: HashMap<String, f64> = HashMap::new();
    for m in &bundle.kmz_meta {
        if !m.es_valvula {
            continue;
        }
        if let Some(c) = &m.codigo_norm {
            area_por_cod.entry(c.clone()).or_insert(m.area_ha.unwrap_or(0.0));
            if match_row(f, &m.programa, &m.modulo, &m.turno, &m.codigo_norm, &m.variedad) {
                ids_activos.insert(c.clone());
                ha_total_map.entry(c.clone()).or_insert(m.area_ha.unwrap_or(0.0));
            }
        }
    }
    let ha_total: f64 = ha_total_map.values().sum();

    // 2. KPIs ejecutivos
    let kg_proyeccion: f64 = bundle
        .proyecciones
        .iter()
        .filter(|r| r.campana == Some(2026) && r.semana == Some(sem))
        .filter(|r| match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad))
        .map(|r| r.kg_proy.unwrap_or(0.0))
        .sum();

    let mut kg_real_conc = 0.0_f64;
    let mut ha_ruta = 0.0_f64;
    for r in &bundle.conciliacion {
        if r.campana == Some(2026)
            && r.semana == Some(sem)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            kg_real_conc += r.kg_sap.unwrap_or(0.0);
            ha_ruta += r.ha_ruta.unwrap_or(0.0);
        }
    }
    let kg_real = if kg_real_conc > 0.0 {
        kg_real_conc
    } else {
        bundle
            .cosecha
            .iter()
            .filter(|r| r.campana == Some(2026) && r.semana == Some(sem))
            .filter(|r| match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad))
            .map(|r| r.kg_total.unwrap_or(0.0))
            .sum()
    };

    let avance_pct = if ha_total > 0.0 {
        ((ha_ruta / ha_total) * 100.0).min(100.0)
    } else {
        0.0
    };
    let rend_kgha = if ha_ruta > 0.0 {
        Some(kg_real / ha_ruta)
    } else {
        None
    };
    let cumplimiento_pct = if kg_proyeccion > 0.0 {
        Some((kg_real / kg_proyeccion) * 100.0)
    } else {
        None
    };

    let escenarios = compute_escenarios_semana(bundle, f, sem, kg_proyeccion);
    let sel_esc = req
        .escenario_id
        .as_deref()
        .and_then(|id| escenarios.iter().find(|e| e.escenario_id == id))
        .or_else(|| escenarios.first());
    let cutoff_idx: usize = sel_esc
        .and_then(|e| e.dia_desde.as_deref())
        .and_then(|d| normalizar_dia_sem(Some(d)))
        .and_then(dia_index)
        .unwrap_or(0);
    let dia_corte_lbl = DIAS_ORDEN.get(cutoff_idx).copied().unwrap_or("Lunes");

    // Pre-indexar kilos diarios SAP por válvula en conciliación (campana 2026, semana sem)
    let mut conc_kg_dias_map: HashMap<String, ([f64; 6], f64)> = HashMap::new();
    for r in &bundle.conciliacion {
        if r.campana == Some(2026) && r.semana == Some(sem) {
            if let Some(cod) = &r.codigo_norm {
                let e = conc_kg_dias_map.entry(cod.clone()).or_insert(([0.0; 6], 0.0));
                e.0[0] += r.kg_lun.unwrap_or(0.0);
                e.0[1] += r.kg_mar.unwrap_or(0.0);
                e.0[2] += r.kg_mie.unwrap_or(0.0);
                e.0[3] += r.kg_jue.unwrap_or(0.0);
                e.0[4] += r.kg_vie.unwrap_or(0.0);
                e.0[5] += r.kg_sab.unwrap_or(0.0);
                e.1 += r.kg_sap.unwrap_or(0.0);
            }
        }
    }

    // Ha proyectadas del escenario seleccionado = Ha reales previas al día de corte + Ha asignadas del escenario (>= corte)
    let has_pasada_rows = bundle
        .ruta_pasadas
        .iter()
        .any(|r| r.campana == Some(2026) && r.semana == Some(sem));

    let (ha_ajuste, avance_ajuste_pct, rend_ajuste_kgha) = if let Some(esc) = sel_esc {
        let mut ha_real_prev_kpi = 0.0_f64;
        if cutoff_idx > 0 {
            if has_pasada_rows {
                for r in &bundle.ruta_pasadas {
                    if r.campana == Some(2026) && r.semana == Some(sem) {
                        if let Some(cod) = &r.codigo_norm {
                            if !ids_activos.contains(cod) {
                                continue;
                            }
                            let dia_fb = normalizar_dia_sem(r.dia_ruta.as_deref());
                            let cells = parse_cells_10(r.cells_str.as_deref(), dia_fb);
                            let mut n_tot = 0usize;
                            let mut n_prev = 0usize;
                            for c in &cells {
                                if let Some(idx) = normalizar_dia_sem(Some(c)).and_then(dia_index) {
                                    n_tot += 1;
                                    if idx < cutoff_idx {
                                        n_prev += 1;
                                    }
                                }
                            }
                            let ha = r.ha_ruta.unwrap_or(0.0);
                            if n_tot > 0 {
                                ha_real_prev_kpi += ha * (n_prev as f64 / n_tot as f64);
                            } else if dia_fb.and_then(dia_index).map_or(false, |idx| idx < cutoff_idx) {
                                ha_real_prev_kpi += ha;
                            }
                        }
                    }
                }
            } else {
                for r in &bundle.conciliacion {
                    if r.campana == Some(2026)
                        && r.semana == Some(sem)
                        && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
                    {
                        if normalizar_dia_sem(r.dia_real.as_deref())
                            .and_then(dia_index)
                            .map_or(false, |idx| idx < cutoff_idx)
                        {
                            ha_real_prev_kpi += r.ha_ruta.unwrap_or(0.0);
                        }
                    }
                }
            }
        }

        let mut ha_proy_kpi = 0.0_f64;
        for r in &bundle.ajustes_valvula {
            if r.campana == Some(2026)
                && r.semana == Some(sem)
                && r.escenario_id.as_deref() == Some(esc.escenario_id.as_str())
            {
                if let Some(cod) = &r.codigo_norm {
                    if !ids_activos.contains(cod) {
                        continue;
                    }
                    if let Some(idx) = normalizar_dia_sem(r.dia_asignado.as_deref()).and_then(dia_index) {
                        if idx >= cutoff_idx {
                            ha_proy_kpi += r.ha_asignada.unwrap_or(0.0);
                        }
                    }
                }
            }
        }

        if esc.tiene_valvulas || ha_proy_kpi > 0.0 {
            let ha_aj = ha_real_prev_kpi + ha_proy_kpi;
            let av_aj = if ha_total > 0.0 {
                Some(((ha_aj / ha_total) * 100.0).min(100.0))
            } else {
                None
            };
            let rend_aj = if ha_aj > 0.0 {
                Some(esc.total_ajustado_kg / ha_aj)
            } else {
                None
            };
            (Some(ha_aj), av_aj, rend_aj)
        } else {
            (None, None, None)
        }
    } else {
        (None, None, None)
    };

    let kpis = ResumenKpis {
        semana: sem,
        kg_proyeccion,
        kg_real,
        ha_ruta,
        ha_total,
        avance_pct,
        rend_kgha,
        cumplimiento_pct,
        kg_ajuste: sel_esc.map(|e| e.total_ajustado_kg),
        ha_ajuste,
        avance_ajuste_pct,
        rend_ajuste_kgha,
        delta_ajuste_pct: sel_esc.and_then(|e| e.delta_vs_proy_pct),
        ultimo_escenario_nombre: sel_esc.map(|e| e.escenario_nombre.clone()),
        escenario_activo_id: sel_esc.map(|e| e.escenario_id.clone()),
        dia_desde_escenario: sel_esc.and_then(|e| e.dia_desde.clone()),
        n_escenarios: escenarios.len(),
    };

    // 3. Construcción de capa del Mapa KMZ
    struct ValMetric {
        valor: f64,
        dia: Option<String>,
        cells: Option<Vec<String>>,
        extra: String,
    }

    let mut val_map: HashMap<String, ValMetric> = HashMap::new();
    let mut destrabe_nivel_por_cod: HashMap<String, (String, String, i32)> = HashMap::new();
    let mut destrabe_turnos_count: HashMap<String, usize> = HashMap::new();
    let es_dia = capa == "ruta_dia";
    let es_destrabe_cat = capa == "destrabe_score";
    let mut label = String::new();
    let mut unit = "";
    let mut palette = "emerald";

    let mut dias_agg_full: [(f64, f64, HashSet<String>); 6] = [
        (0.0, 0.0, HashSet::new()),
        (0.0, 0.0, HashSet::new()),
        (0.0, 0.0, HashSet::new()),
        (0.0, 0.0, HashSet::new()),
        (0.0, 0.0, HashSet::new()),
        (0.0, 0.0, HashSet::new()),
    ];
    let mut dias_es_campo = [false; 6];
    let dia_filtro_idx: Option<usize> = req
        .dia_filtro
        .as_deref()
        .and_then(|d| normalizar_dia_sem(Some(d)))
        .and_then(dia_index);
    let mut dia_comparativo: Option<DiaComparativo> = None;

    if es_dia {
        // Real por pasada o conciliación (incluyendo kilos/ha diarios reportados en Campo desde Google Sheets)
        // cod -> (dia, kg_tot, ha_tot, cells, kg_campo_dias, ha_campo_dias)
        let mut real_map: HashMap<String, (String, f64, f64, Vec<String>, [f64; 6], [f64; 6])> = HashMap::new();

        if has_pasada_rows {
            for r in &bundle.ruta_pasadas {
                if r.campana == Some(2026) && r.semana == Some(sem) && r.num_pasada == Some(pasada) {
                    if let Some(cod) = &r.codigo_norm {
                        let dia = normalizar_dia_sem(r.dia_ruta.as_deref()).map(|s| s.to_string());
                        let cells = parse_cells_10(r.cells_str.as_deref(), dia.as_deref());
                        let kg_sap_v = conc_kg_dias_map.get(cod).map(|x| x.1).unwrap_or(0.0);
                        let kg_campo_tot = r.kg_ruta.unwrap_or(0.0);
                        let kg = if kg_sap_v > 0.0 { kg_sap_v } else { kg_campo_tot };
                        let ha = r.ha_ruta.unwrap_or(0.0);

                        let mut cell_cnt = [0usize; 6];
                        let mut n_tot = 0usize;
                        for c in &cells {
                            if let Some(idx) = normalizar_dia_sem(Some(c)).and_then(dia_index) {
                                cell_cnt[idx] += 1;
                                n_tot += 1;
                            }
                        }
                        let kg_c_dias = r.kg_dias.unwrap_or_else(|| {
                            let mut arr = [0.0; 6];
                            if n_tot > 0 && kg_campo_tot > 0.0 {
                                for i in 0..6 {
                                    arr[i] = kg_campo_tot * (cell_cnt[i] as f64 / n_tot as f64);
                                }
                            } else if let Some(di) = dia.as_deref().and_then(dia_index) {
                                arr[di] = kg_campo_tot;
                            }
                            arr
                        });
                        let ha_c_dias = r.ha_dias.unwrap_or_else(|| {
                            let mut arr = [0.0; 6];
                            if n_tot > 0 && ha > 0.0 {
                                for i in 0..6 {
                                    arr[i] = ha * (cell_cnt[i] as f64 / n_tot as f64);
                                }
                            } else if let Some(di) = dia.as_deref().and_then(dia_index) {
                                arr[di] = ha;
                            }
                            arr
                        });

                        if let Some(d) = dia.or_else(|| cells.iter().find(|x| !x.is_empty()).cloned()) {
                            real_map.insert(cod.clone(), (d, kg, ha, cells, kg_c_dias, ha_c_dias));
                        }
                    }
                }
            }
        } else {
            for r in &bundle.conciliacion {
                if r.campana == Some(2026) && r.semana == Some(sem) {
                    if let (Some(cod), Some(d)) = (&r.codigo_norm, normalizar_dia_sem(r.dia_real.as_deref())) {
                        let cells = parse_cells_10(None, Some(d));
                        let mut ha_c = [0.0; 6];
                        if let Some(di) = dia_index(d) {
                            ha_c[di] = r.ha_ruta.unwrap_or(0.0);
                        }
                        real_map.insert(cod.clone(), (d.to_string(), r.kg_sap.unwrap_or(0.0), r.ha_ruta.unwrap_or(0.0), cells, [0.0; 6], ha_c));
                    }
                }
            }
        }

        // Precalcular reales diarios (SAP vs Campo) y proyectados diarios (del escenario activo) para comparativo del día
        let mut real_sap_dia = [0.0_f64; 6];
        let mut real_campo_dia = [0.0_f64; 6];
        let mut real_ha_dia = [0.0_f64; 6];
        let mut real_valv_dia: [HashSet<String>; 6] = Default::default();
        let mut real_cod_dia: HashMap<(String, usize), (f64, f64, bool)> = HashMap::new();

        for (cod, (_dia, _kg, _ha, _cells, kg_c_d, ha_c_d)) in &real_map {
            let conc_d = conc_kg_dias_map.get(cod).map(|x| x.0).unwrap_or([0.0; 6]);
            let is_active = ids_activos.contains(cod);
            for i in 0..6 {
                let kg_s = conc_d[i];
                let kg_c = kg_c_d[i];
                let ha_i = ha_c_d[i];
                let use_campo = kg_s <= 0.0 && (kg_c > 0.0 || ha_i > 0.0);
                let kg_eff = if kg_s > 0.0 { kg_s } else { kg_c };
                if kg_eff > 0.0 || ha_i > 0.0 {
                    real_cod_dia.insert((cod.clone(), i), (kg_eff, ha_i, use_campo));
                    if is_active {
                        real_sap_dia[i] += kg_s;
                        real_campo_dia[i] += kg_c;
                        real_ha_dia[i] += ha_i;
                        if ha_i > 0.0 || kg_eff > 0.0 {
                            real_valv_dia[i].insert(cod.clone());
                        }
                    }
                }
            }
        }

        let mut proy_kg_dia = [0.0_f64; 6];
        let mut proy_ha_dia = [0.0_f64; 6];
        let mut proy_valv_dia: [HashSet<String>; 6] = Default::default();
        let mut proy_cod_dia: HashMap<(String, usize), (f64, f64)> = HashMap::new();
        if let Some(esc) = sel_esc {
            for r in &bundle.ajustes_valvula {
                if r.campana == Some(2026)
                    && r.semana == Some(sem)
                    && r.num_pasada == Some(pasada)
                    && r.escenario_id.as_deref() == Some(esc.escenario_id.as_str())
                {
                    if let (Some(cod), Some(d_idx)) = (
                        &r.codigo_norm,
                        normalizar_dia_sem(r.dia_asignado.as_deref()).and_then(dia_index),
                    ) {
                        let kg_a = r.kg_asignado.unwrap_or(0.0);
                        let ha_a = r.ha_asignada.unwrap_or(0.0);
                        if kg_a > 0.0 || ha_a > 0.0 {
                            let e = proy_cod_dia.entry((cod.clone(), d_idx)).or_insert((0.0, 0.0));
                            e.0 += kg_a;
                            e.1 += ha_a;
                            if ids_activos.contains(cod) {
                                proy_kg_dia[d_idx] += kg_a;
                                proy_ha_dia[d_idx] += ha_a;
                                proy_valv_dia[d_idx].insert(cod.clone());
                            }
                        }
                    }
                }
            }
        }

        if let Some(di) = dia_filtro_idx {
            let es_c = real_sap_dia[di] <= 0.0 && (real_campo_dia[di] > 0.0 || real_ha_dia[di] > 0.0);
            let r_kg = if real_sap_dia[di] > 0.0 { real_sap_dia[di] } else { real_campo_dia[di] };
            let r_ha = real_ha_dia[di];
            let p_kg = proy_kg_dia[di];
            let p_ha = proy_ha_dia[di];
            dia_comparativo = Some(DiaComparativo {
                dia: DIAS_ORDEN[di].to_string(),
                es_campo: es_c,
                real_kg: r_kg,
                real_ha: r_ha,
                real_valvulas: real_valv_dia[di].len(),
                proy_kg: p_kg,
                proy_ha: p_ha,
                proy_valvulas: proy_valv_dia[di].len(),
                avance_ha_pct: if p_ha > 0.0 { Some((r_ha / p_ha) * 100.0) } else { None },
                avance_kg_pct: if p_kg > 0.0 { Some((r_kg / p_kg) * 100.0) } else { None },
                escenario_nombre: sel_esc.map(|e| e.escenario_nombre.clone()),
            });
        }

        if modo_ruta == "real" {
            label = format!("Ruta Real ({}) · S{}", pas_lbl, sem);
            for i in 0..6 {
                let use_c = real_sap_dia[i] <= 0.0 && real_campo_dia[i] > 0.0;
                dias_agg_full[i].0 = if real_sap_dia[i] > 0.0 { real_sap_dia[i] } else { real_campo_dia[i] };
                dias_agg_full[i].1 = real_ha_dia[i];
                dias_agg_full[i].2 = real_valv_dia[i].clone();
                dias_es_campo[i] = use_c;
            }

            for (cod, (dia, kg, ha, cells, _kg_c_d, _ha_c_d)) in real_map {
                let area = area_por_cod.get(&cod).copied().unwrap_or(0.0);
                let pct_txt = resumen_cells_txt(&cells);
                let ha_pct = if area > 0.0 {
                    format!(" ({}%)", fmt_num(((ha / area) * 100.0).min(100.0), 0))
                } else {
                    String::new()
                };
                let extra = format!(
                    "{} · {} · {} kg · {} ha{}",
                    pas_lbl,
                    if pct_txt.is_empty() { &dia } else { &pct_txt },
                    fmt_num(kg, 0),
                    fmt_num(ha, 2),
                    ha_pct
                );
                val_map.insert(
                    cod,
                    ValMetric {
                        valor: kg,
                        dia: Some(dia),
                        cells: Some(cells),
                        extra,
                    },
                );
            }
        } else {
            // Escenario seleccionado (por defecto el último ajuste realizado)
            let chosen_esc: Option<(String, String)> = sel_esc
                .map(|e| (e.escenario_id.clone(), e.escenario_nombre.clone()))
                .or_else(|| {
                    let mut latest_esc: Option<(String, String, String)> = None;
                    for r in &bundle.ajustes_valvula {
                        if r.campana == Some(2026) && r.semana == Some(sem) && r.num_pasada == Some(pasada) {
                            if let Some(eid) = &r.escenario_id {
                                let fe = norm_ts_key(r.fecha_ajuste_esc.as_deref().unwrap_or_default());
                                let nom = r.escenario_nombre.clone().unwrap_or_else(|| eid.clone());
                                if latest_esc.as_ref().map_or(true, |(_, _, cur_f)| fe > *cur_f) {
                                    latest_esc = Some((eid.clone(), nom, fe));
                                }
                            }
                        }
                    }
                    latest_esc.map(|(id, nom, _)| (id, nom))
                });

            let esc_lbl_title = chosen_esc
                .as_ref()
                .map(|(_, nom)| format!("{} (desde {})", nom, dia_corte_lbl))
                .unwrap_or_else(|| "Sin ajuste".to_string());
            label = format!("Ruta Proyectada ({}) · {} · S{}", pas_lbl, esc_lbl_title, sem);

            // 1) Cosecha real estrictamente previa al día de inicio del ajuste (< cutoff_idx)
            let mut real_prev_map: HashMap<String, (String, f64, f64, Vec<String>)> = HashMap::new();
            if cutoff_idx > 0 {
                for i in 0..cutoff_idx {
                    let use_c = real_sap_dia[i] <= 0.0 && real_campo_dia[i] > 0.0;
                    dias_agg_full[i].0 = if real_sap_dia[i] > 0.0 { real_sap_dia[i] } else { real_campo_dia[i] };
                    dias_agg_full[i].1 = real_ha_dia[i];
                    dias_agg_full[i].2 = real_valv_dia[i].clone();
                    dias_es_campo[i] = use_c;
                }
                for (cod, (dia, kg, ha, cells, kg_c_d, ha_c_d)) in &real_map {
                    let mut cell_cnt = [0usize; 6];
                    let mut n_tot = 0usize;
                    let mut n_prev = 0usize;
                    let mut cells_prev = vec![String::new(); 10];
                    for (slot_i, c) in cells.iter().take(10).enumerate() {
                        if let Some(idx) = normalizar_dia_sem(Some(c)).and_then(dia_index) {
                            n_tot += 1;
                            cell_cnt[idx] += 1;
                            if idx < cutoff_idx {
                                n_prev += 1;
                                cells_prev[slot_i] = c.clone();
                            }
                        }
                    }
                    let conc_d = conc_kg_dias_map.get(cod).map(|x| x.0).unwrap_or([0.0; 6]);
                    let ha_prev: f64 = (0..cutoff_idx).map(|i| ha_c_d[i]).sum();
                    let kg_prev: f64 = (0..cutoff_idx)
                        .map(|i| if conc_d[i] > 0.0 { conc_d[i] } else { kg_c_d[i] })
                        .sum();
                    let ha_prev_eff = if ha_prev > 0.0 {
                        ha_prev
                    } else if n_tot > 0 {
                        *ha * (n_prev as f64 / n_tot as f64)
                    } else {
                        0.0
                    };
                    let kg_prev_eff = if kg_prev > 0.0 {
                        kg_prev
                    } else if n_tot > 0 {
                        *kg * (n_prev as f64 / n_tot as f64)
                    } else {
                        0.0
                    };

                    if n_prev > 0 || ha_prev_eff > 0.0 || kg_prev_eff > 0.0 {
                        let best_prev_dia = (0..cutoff_idx)
                            .max_by_key(|&i| cell_cnt[i])
                            .filter(|&i| cell_cnt[i] > 0)
                            .map(|i| DIAS_ORDEN[i].to_string())
                            .unwrap_or_else(|| dia.clone());
                        real_prev_map.insert(cod.clone(), (best_prev_dia, kg_prev_eff, ha_prev_eff, cells_prev));
                    }
                }
            }

            // 2) Ruta proyectada del escenario elegido (>= cutoff_idx)
            let mut proy_map: HashMap<String, (String, f64, f64, Vec<(String, f64)>)> = HashMap::new();
            if let Some((ult_id, _)) = chosen_esc {
                let mut by_cod_dia: HashMap<String, HashMap<String, (f64, f64)>> = HashMap::new();
                for r in &bundle.ajustes_valvula {
                    if r.campana == Some(2026)
                        && r.semana == Some(sem)
                        && r.num_pasada == Some(pasada)
                        && r.escenario_id.as_deref() == Some(ult_id.as_str())
                    {
                        if let (Some(cod), Some(d)) = (&r.codigo_norm, normalizar_dia_sem(r.dia_asignado.as_deref())) {
                            if let Some(d_idx) = dia_index(d) {
                                if d_idx < cutoff_idx {
                                    continue;
                                }
                                let kg_a = r.kg_asignado.unwrap_or(0.0);
                                let ha_a = r.ha_asignada.unwrap_or(0.0);
                                let e = by_cod_dia
                                    .entry(cod.clone())
                                    .or_default()
                                    .entry(d.to_string())
                                    .or_insert((0.0, 0.0));
                                e.0 += kg_a;
                                e.1 += ha_a;

                                if ids_activos.contains(cod) && (kg_a > 0.0 || ha_a > 0.0) {
                                    dias_agg_full[d_idx].0 += kg_a;
                                    dias_agg_full[d_idx].1 += ha_a;
                                    dias_agg_full[d_idx].2.insert(cod.clone());
                                }
                            }
                        }
                    }
                }
                for (cod, dmap) in by_cod_dia {
                    let mut best_dia = String::new();
                    let mut best_kg = -1.0;
                    let mut sum_kg = 0.0;
                    let mut sum_ha = 0.0;
                    let mut list = Vec::new();
                    for (d, (kg, ha)) in dmap {
                        sum_kg += kg;
                        sum_ha += ha;
                        if kg > best_kg {
                            best_kg = kg;
                            best_dia = d.clone();
                        }
                        list.push((d, ha));
                    }
                    list.sort_by_key(|(d, _)| dia_index(d).unwrap_or(9));
                    proy_map.insert(cod, (best_dia, sum_kg, sum_ha, list));
                }
            }

            let mut all_cods: HashSet<String> = real_prev_map.keys().cloned().collect();
            all_cods.extend(proy_map.keys().cloned());
            for cod in all_cods {
                let rm = real_prev_map.get(&cod);
                let pm = proy_map.get(&cod);
                let area = area_por_cod.get(&cod).copied().unwrap_or(1.0);
                let (kg_r, ha_r, cells_r, dia_r) = rm
                    .map(|x| (x.1, x.2, Some(&x.3), Some(x.0.clone())))
                    .unwrap_or((0.0, 0.0, None, None));
                let (kg_p, ha_p, dias_p, dia_p) = pm
                    .map(|x| (x.1, x.2, x.3.as_slice(), Some(x.0.clone())))
                    .unwrap_or((0.0, 0.0, &[], None));
                let cells = combinar_cells_proy(cells_r, dias_p, area);
                let pct_txt = resumen_cells_txt(&cells);
                let extra = format!(
                    "{} · {} · Real (<{}): {} kg ({} ha) · Proy (≥{}): {} kg ({} ha)",
                    pas_lbl,
                    pct_txt,
                    dia_corte_lbl,
                    fmt_num(kg_r, 0),
                    fmt_num(ha_r, 2),
                    dia_corte_lbl,
                    fmt_num(kg_p, 0),
                    fmt_num(ha_p, 2)
                );
                val_map.insert(
                    cod,
                    ValMetric {
                        valor: kg_r + kg_p,
                        dia: dia_p.or(dia_r),
                        cells: Some(cells),
                        extra,
                    },
                );
            }
        }

        // Si el usuario seleccionó un día específico (ej. Jueves / Hoy), filtrar el mapa solo a ese día y comparar Real vs Proy en tooltip
        if let Some(di) = dia_filtro_idx {
            let dia_nom = DIAS_ORDEN[di];
            label = format!("{} · Solo {}", label, dia_nom);
            let mut filtered_map: HashMap<String, ValMetric> = HashMap::new();
            for (cod, mut vm) in val_map {
                let has_cell = vm
                    .cells
                    .as_ref()
                    .map_or(false, |cs| cs.iter().any(|c| c == dia_nom));
                let has_dia = vm.dia.as_deref() == Some(dia_nom);
                if !has_cell && !has_dia {
                    continue;
                }
                if let Some(cs) = vm.cells.as_mut() {
                    for slot in cs.iter_mut() {
                        if slot != dia_nom {
                            slot.clear();
                        }
                    }
                }
                let (rk, rh, is_c) = real_cod_dia.get(&(cod.clone(), di)).copied().unwrap_or((0.0, 0.0, false));
                let (pk, ph) = proy_cod_dia.get(&(cod.clone(), di)).copied().unwrap_or((0.0, 0.0));
                let src_lbl = if is_c { "Campo" } else { "SAP" };
                vm.dia = Some(dia_nom.to_string());
                vm.extra = format!(
                    "{} · {} · Real ({}): {} kg ({} ha) · Proy: {} kg ({} ha)",
                    pas_lbl,
                    dia_nom,
                    src_lbl,
                    fmt_num(rk, 0),
                    fmt_num(rh, 2),
                    fmt_num(pk, 0),
                    fmt_num(ph, 2)
                );
                filtered_map.insert(cod, vm);
            }
            val_map = filtered_map;
        }
    } else if capa == "real_kgha" {
        label = format!("Rendimiento Real SAP × Ruta · S{}", sem);
        unit = "kg/ha";
        palette = "emerald";
        for r in &bundle.conciliacion {
            if r.semana == Some(sem) {
                if let (Some(cod), Some(val)) = (&r.codigo_norm, r.rend_sap_ruta) {
                    val_map.insert(
                        cod.clone(),
                        ValMetric {
                            valor: val,
                            dia: None,
                            cells: None,
                            extra: format!(
                                "SAP: {} kg · Ruta: {} ha ({}%)",
                                fmt_num(r.kg_sap.unwrap_or(0.0), 0),
                                fmt_num(r.ha_ruta.unwrap_or(0.0), 2),
                                fmt_num(r.avance_pct.unwrap_or(0.0), 0)
                            ),
                        },
                    );
                }
            }
        }
    } else if capa == "acum_kgha" {
        label = format!("Rendimiento Acumulado Campaña (hasta S{})", sem);
        unit = "kg/ha";
        palette = "emerald";
        let ord_s = orden_semana_campana(sem);
        let mut acc: HashMap<String, (f64, HashSet<i32>)> = HashMap::new();
        for r in &bundle.cosecha {
            if r.campana == Some(2026) {
                if let (Some(cod), Some(sw)) = (&r.codigo_norm, r.semana) {
                    if orden_semana_campana(sw) <= ord_s {
                        let e = acc.entry(cod.clone()).or_insert((0.0, HashSet::new()));
                        e.0 += r.kg_total.unwrap_or(0.0);
                        e.1.insert(sw);
                    }
                }
            }
        }
        for (cod, (kg_tot, sems)) in acc {
            let area = area_por_cod.get(&cod).copied().unwrap_or(0.0);
            if area > 0.0 {
                val_map.insert(
                    cod,
                    ValMetric {
                        valor: kg_tot / area,
                        dia: None,
                        cells: None,
                        extra: format!(
                            "Acum: {} t ({} kg) · {} ha · {} sem.",
                            fmt_num(kg_tot / 1000.0, 1),
                            fmt_num(kg_tot, 0),
                            fmt_num(area, 2),
                            sems.len()
                        ),
                    },
                );
            }
        }
    } else if capa == "avance_ruta" {
        label = format!("Avance Físico Ruta ({}) · S{}", pas_lbl, sem);
        unit = "%";
        palette = "blue";
        let mut ha_pas_cod: HashMap<String, f64> = HashMap::new();
        if has_pasada_rows {
            for r in &bundle.ruta_pasadas {
                if r.campana == Some(2026) && r.semana == Some(sem) && r.num_pasada == Some(pasada) {
                    if let Some(cod) = &r.codigo_norm {
                        *ha_pas_cod.entry(cod.clone()).or_insert(0.0) += r.ha_ruta.unwrap_or(0.0);
                    }
                }
            }
        } else if pasada == 1 {
            for r in &bundle.conciliacion {
                if r.campana == Some(2026) && r.semana == Some(sem) {
                    if let Some(cod) = &r.codigo_norm {
                        *ha_pas_cod.entry(cod.clone()).or_insert(0.0) += r.ha_ruta.unwrap_or(0.0);
                    }
                }
            }
        }
        // Incluir TODAS las válvulas activas (0% si aún no fueron recorridas) para que el avance agrupado sea sum(ha_ruta) / sum(area_ha)
        for (cod, &area) in &area_por_cod {
            if !ids_activos.contains(cod) || area <= 0.0 {
                continue;
            }
            let ha_r = ha_pas_cod.get(cod).copied().unwrap_or(0.0);
            let av = ((ha_r / area) * 100.0).min(100.0);
            let kg_sap = conc_kg_dias_map.get(cod).map(|x| x.1).unwrap_or(0.0);
            val_map.insert(
                cod.clone(),
                ValMetric {
                    valor: av,
                    dia: None,
                    cells: None,
                    extra: format!(
                        "{} · Ha Ruta: {} / {} ha · SAP: {} kg",
                        pas_lbl,
                        fmt_num(ha_r, 2),
                        fmt_num(area, 2),
                        fmt_num(kg_sap, 0)
                    ),
                },
            );
        }
    } else if capa == "proy_kgha" {
        label = format!("Proyección Semanal · S{}", sem);
        unit = "kg/ha";
        palette = "blue";
        let mut proy_mt: HashMap<(String, String), f64> = HashMap::new();
        for r in &bundle.proyecciones {
            if r.campana == Some(2026) && r.semana == Some(sem) {
                if let (Some(m), Some(t)) = (&r.modulo, &r.turno) {
                    *proy_mt.entry((m.clone(), t.clone())).or_insert(0.0) += r.kg_proy.unwrap_or(0.0);
                }
            }
        }
        let mut area_mt: HashMap<(String, String), f64> = HashMap::new();
        let mut seen_c: HashSet<String> = HashSet::new();
        for m in &bundle.kmz_meta {
            if m.es_valvula {
                if let (Some(c), Some(mo), Some(tu)) = (&m.codigo_norm, &m.modulo, &m.turno) {
                    if seen_c.insert(c.clone()) {
                        *area_mt.entry((mo.clone(), tu.clone())).or_insert(0.0) += m.area_ha.unwrap_or(0.0);
                    }
                }
            }
        }
        for m in &bundle.kmz_meta {
            if m.es_valvula {
                if let (Some(c), Some(mo), Some(tu)) = (&m.codigo_norm, &m.modulo, &m.turno) {
                    let key = (mo.clone(), tu.clone());
                    if let (Some(&kg_p), Some(&ha_mt)) = (proy_mt.get(&key), area_mt.get(&key)) {
                        if ha_mt > 0.0 {
                            val_map.insert(
                                c.clone(),
                                ValMetric {
                                    valor: kg_p / ha_mt,
                                    dia: None,
                                    cells: None,
                                    extra: format!("Proy Turno: {} kg", fmt_num(kg_p, 0)),
                                },
                            );
                        }
                    }
                }
            }
        }
    } else if capa == "destrabe_score" {
        label = format!("Alertas de Destrabe & Sobreproyección · S{}", sem);
        unit = "pts";
        palette = "thermal";
        let dd = crate::analytics::destrabe::compute_destrabe_rows(bundle, f, sem);
        let nivel_prio = |n: &str| -> u8 {
            match n {
                "ROJA_NUEVO" => 5,
                "ROJA_COLA" => 4,
                "AMBAR" => 3,
                "AZUL_SOBREPROY" => 2,
                _ => 1,
            }
        };
        let mut mt_map: HashMap<(String, String), (i32, String, String, f64, usize, Option<f64>)> = HashMap::new();
        for r in dd {
            let e = mt_map
                .entry((r.modulo.clone(), r.turno.clone()))
                .or_insert((r.score, r.nivel.clone(), r.nivel_label.clone(), 0.0, 0, r.var_proy_vs_reals1_pct));
            if nivel_prio(&r.nivel) > nivel_prio(&e.1) || (nivel_prio(&r.nivel) == nivel_prio(&e.1) && r.score > e.0) {
                e.0 = r.score;
                e.1 = r.nivel.clone();
                e.2 = r.nivel_label.clone();
                e.5 = r.var_proy_vs_reals1_pct;
            }
            if let Some(vp) = r.verde_pl {
                e.3 += vp;
                e.4 += 1;
            }
        }
        for (_, (_, niv, _, _, _, _)) in &mt_map {
            *destrabe_turnos_count.entry(niv.clone()).or_insert(0) += 1;
        }
        for m in &bundle.kmz_meta {
            if m.es_valvula {
                if let (Some(c), Some(mo), Some(tu)) = (&m.codigo_norm, &m.modulo, &m.turno) {
                    if let Some((sc, niv, niv_lbl, sv, nv, var_p)) = mt_map.get(&(mo.clone(), tu.clone())) {
                        let v_pl = if *nv > 0 { sv / *nv as f64 } else { f64::NAN };
                        let var_txt = var_p
                            .map(|vp| format!(" · ΔProy/Real S-1: {}{}%", if vp >= 0.0 { "+" } else { "" }, fmt_num(vp, 1)))
                            .unwrap_or_default();
                        destrabe_nivel_por_cod.insert(c.clone(), (niv.clone(), niv_lbl.clone(), *sc));
                        val_map.insert(
                            c.clone(),
                            ValMetric {
                                valor: *sc as f64,
                                dia: None,
                                cells: None,
                                extra: format!("<b>{}</b> (Score {}) · Verde: {}/pl{}", niv_lbl, sc, fmt_num(v_pl, 0), var_txt),
                            },
                        );
                    }
                }
            }
        }
    } else if capa == "conteo_floral" || capa == "conteo_fruto" {
        let is_floral = capa == "conteo_floral";
        label = if is_floral {
            "Conteo Floral (Botón + Flor)".to_string()
        } else {
            "Conteo Fruto Total".to_string()
        };
        unit = if is_floral { "org/pl" } else { "frut/pl" };
        palette = if is_floral { "amber" } else { "emerald" };
        let max_s = bundle
            .conteo
            .iter()
            .filter(|r| r.campana == Some(2026) && r.semana.unwrap_or(999) <= sem)
            .filter_map(|r| r.semana)
            .max();
        if let Some(us) = max_s {
            let mut acc: HashMap<String, (f64, f64, f64, usize)> = HashMap::new();
            for r in &bundle.conteo {
                if r.campana == Some(2026) && r.semana == Some(us) {
                    if let Some(cod) = &r.codigo_norm {
                        let e = acc.entry(cod.clone()).or_insert((0.0, 0.0, 0.0, 0));
                        if is_floral {
                            e.0 += r.total_floral_pl.unwrap_or(0.0);
                            e.1 += r.boton_pl.unwrap_or(0.0);
                            e.2 += r.flor_pl.unwrap_or(0.0);
                        } else {
                            e.0 += r.total_fruto_pl.unwrap_or(0.0);
                            e.1 += r.verde_pl.unwrap_or(0.0);
                            e.2 += r.madura_pl.unwrap_or(0.0);
                        }
                        e.3 += 1;
                    }
                }
            }
            for (cod, (v, a, b, n)) in acc {
                let nf = n as f64;
                let extra = if is_floral {
                    format!("S{} · Botón: {} · Flor: {}", us, fmt_num(a / nf, 1), fmt_num(b / nf, 1))
                } else {
                    format!("S{} · Verde: {} · Madura: {}", us, fmt_num(a / nf, 1), fmt_num(b / nf, 1))
                };
                val_map.insert(
                    cod,
                    ValMetric {
                        valor: v / nf,
                        dia: None,
                        cells: None,
                        extra,
                    },
                );
            }
        }
    } else if capa == "frec_dias" {
        label = format!("Frecuencia de Cosecha · S{}", sem);
        unit = "días";
        palette = "amber";
        let mut latest: HashMap<String, (i32, f64)> = HashMap::new();
        for r in &bundle.frecuencia {
            if let (Some(cod), Some(sw), Some(fd)) = (&r.codigo_norm, r.semana, r.frec_dias) {
                if sw <= sem {
                    let e = latest.entry(cod.clone()).or_insert((sw, fd));
                    if sw >= e.0 {
                        *e = (sw, fd);
                    }
                }
            }
        }
        for (cod, (sw, fd)) in latest {
            val_map.insert(
                cod,
                ValMetric {
                    valor: fd,
                    dia: None,
                    cells: None,
                    extra: format!("Últ. vuelta S{} · Intervalo: {} días", sw, fmt_num(fd, 1)),
                },
            );
        }
    } else if capa == "maduracion_dias" {
        label = "Días de Maduración".to_string();
        unit = "días";
        palette = "violet";
        let mut acc: HashMap<(String, String), (f64, usize)> = HashMap::new();
        for r in &bundle.maduracion_dias {
            if let (Some(mo), Some(va), Some(d)) = (&r.modulo, &r.variedad, r.dias_maduracion) {
                let e = acc.entry((mo.clone(), va.clone())).or_insert((0.0, 0));
                e.0 += d;
                e.1 += 1;
            }
        }
        for m in &bundle.kmz_meta {
            if m.es_valvula {
                if let (Some(c), Some(mo), Some(va)) = (&m.codigo_norm, &m.modulo, &m.variedad) {
                    if let Some(&(s_d, n)) = acc.get(&(mo.clone(), va.clone())) {
                        val_map.insert(
                            c.clone(),
                            ValMetric {
                                valor: s_d / n as f64,
                                dia: None,
                                cells: None,
                                extra: format!("Módulo {} · {}", mo, va),
                            },
                        );
                    }
                }
            }
        }
    } else if capa == "temp_media" || capa == "temp_anomalia" {
        let es_anom = capa == "temp_anomalia";
        label = if es_anom {
            format!("Anomalía Térmica · S{}", sem)
        } else {
            format!("Temperatura Media · S{}", sem)
        };
        unit = "°C";
        palette = "thermal";
        let use_sem = if bundle.clima.iter().any(|r| r.semana == Some(sem) && r.variable.as_deref() == Some("Temperatura promedio")) {
            sem
        } else {
            bundle
                .clima
                .iter()
                .filter(|r| r.variable.as_deref() == Some("Temperatura promedio"))
                .filter_map(|r| r.semana)
                .max()
                .unwrap_or(sem)
        };
        let mut zmap: HashMap<String, (f64, f64, usize)> = HashMap::new();
        for r in &bundle.clima {
            if r.semana == Some(use_sem) && r.variable.as_deref() == Some("Temperatura promedio") {
                if let Some(z) = &r.zona {
                    let e = zmap.entry(z.clone()).or_insert((0.0, 0.0, 0));
                    e.0 += r.valor.unwrap_or(0.0);
                    e.1 += r.delta_hist.unwrap_or(0.0);
                    e.2 += 1;
                }
            }
        }
        for m in &bundle.kmz_meta {
            if m.es_valvula {
                if let (Some(c), Some(z)) = (&m.codigo_norm, &m.zona_clima) {
                    if let Some(&(so, sd, n)) = zmap.get(z) {
                        let vo = so / n as f64;
                        let vd = sd / n as f64;
                        val_map.insert(
                            c.clone(),
                            ValMetric {
                                valor: if es_anom { vd } else { vo },
                                dia: None,
                                cells: None,
                                extra: format!("Estación {} · Obs: {}°C (Δ {}°C)", z, fmt_num(vo, 1), fmt_num(vd, 1)),
                            },
                        );
                    }
                }
            }
        }
    }

    // Agrupación dinámica del mapa según "Agrupar por Dimensiones" (para capas numéricas; excluye Ruta por Día y Válvula)
    // Regla operativa: Alertas de Destrabe (Score 0–100) siempre se muestra por Turno (Módulo + Turno) salvo desglose por Válvula
    let allowed_dims = ["Programa", "Breeder", "Modulo", "Turno", "Variedad"];
    let has_valv_dim = req.group_by.iter().any(|d| d == "Valvula");
    let mut cols_g_map: Vec<&str> = if capa == "destrabe_score" && !has_valv_dim {
        vec!["Modulo", "Turno"]
    } else {
        req.group_by
            .iter()
            .filter_map(|d| allowed_dims.iter().copied().find(|&a| a == d.as_str()))
            .collect()
    };
    if cols_g_map.contains(&"Turno") && !cols_g_map.contains(&"Modulo") {
        cols_g_map.insert(0, "Modulo");
    }
    let es_agrupado_mapa = !es_dia && !has_valv_dim && !cols_g_map.is_empty();
    let mut group_overlay: Option<serde_json::Value> = None;

    let make_grp_key = |m: &KmzMetaRow, cols: &[&str]| -> String {
        cols.iter()
            .map(|&c| match c {
                "Programa" => m.programa.as_deref().unwrap_or("NA").to_string(),
                "Breeder" => m.breeder.as_deref().unwrap_or("NA").to_string(),
                "Modulo" => m.modulo.as_deref().unwrap_or("NA").to_string(),
                "Turno" => m.turno.as_deref().unwrap_or("NA").to_string(),
                "Variedad" => m.variedad.as_deref().unwrap_or("NA").to_string(),
                _ => "NA".to_string(),
            })
            .collect::<Vec<_>>()
            .join("||")
    };
    let make_grp_lbl = |m: &KmzMetaRow, cols: &[&str]| -> String {
        cols.iter()
            .map(|&c| match c {
                "Programa" => m.programa.as_deref().map(etiqueta_programa_comercial).unwrap_or_else(|| "—".into()),
                "Breeder" => m.breeder.clone().unwrap_or_else(|| "—".into()),
                "Modulo" => m.modulo.as_deref().map(|x| format!("M{}", x)).unwrap_or_else(|| "—".into()),
                "Turno" => m.turno.as_deref().map(|x| format!("T{}", x)).unwrap_or_else(|| "—".into()),
                "Variedad" => m.variedad.clone().unwrap_or_else(|| "—".into()),
                _ => "—".into(),
            })
            .collect::<Vec<_>>()
            .join(" · ")
    };

    if es_agrupado_mapa {
        let usa_peso_ha = matches!(capa, "real_kgha" | "acum_kgha" | "avance_ruta" | "proy_kgha");
        let usa_max_val = capa == "destrabe_score";

        struct GrpAcc {
            lbl: String,
            n_valv: usize,
            ha_tot: f64,
            w_num: f64,
            w_den: f64,
            sum_v: f64,
            cnt_v: usize,
            max_v: f64,
            lon_sum: f64,
            lat_sum: f64,
            coord_n: usize,
        }
        let mut g_acc: HashMap<String, GrpAcc> = HashMap::new();
        let mut seen_unq: HashSet<String> = HashSet::new();

        for m in &bundle.kmz_meta {
            if !m.es_valvula {
                continue;
            }
            let cod = m.codigo_norm.as_deref().unwrap_or("");
            if !ids_activos.contains(cod) || !seen_unq.insert(cod.to_string()) {
                continue;
            }
            let gkey = make_grp_key(m, &cols_g_map);
            let glbl = make_grp_lbl(m, &cols_g_map);
            let ha = m.area_ha.unwrap_or(0.0);
            let e = g_acc.entry(gkey).or_insert(GrpAcc {
                lbl: glbl,
                n_valv: 0,
                ha_tot: 0.0,
                w_num: 0.0,
                w_den: 0.0,
                sum_v: 0.0,
                cnt_v: 0,
                max_v: f64::NEG_INFINITY,
                lon_sum: 0.0,
                lat_sum: 0.0,
                coord_n: 0,
            });
            e.n_valv += 1;
            e.ha_tot += ha;
            if let (Some(lo), Some(la)) = (m.lon, m.lat) {
                e.lon_sum += lo;
                e.lat_sum += la;
                e.coord_n += 1;
            }
            if let Some(vm) = val_map.get(cod) {
                if vm.valor.is_finite() {
                    if ha > 0.0 {
                        e.w_num += vm.valor * ha;
                        e.w_den += ha;
                    }
                    e.sum_v += vm.valor;
                    e.cnt_v += 1;
                    if vm.valor > e.max_v {
                        e.max_v = vm.valor;
                    }
                }
            }
        }

        let mut grp_val: HashMap<String, (String, f64, usize, f64, Option<(f64, f64)>)> = HashMap::new();
        for (gk, a) in g_acc {
            let vg = if usa_peso_ha {
                if a.w_den > 0.0 {
                    a.w_num / a.w_den
                } else if a.cnt_v > 0 {
                    a.sum_v / a.cnt_v as f64
                } else {
                    f64::NAN
                }
            } else if usa_max_val {
                if a.cnt_v > 0 { a.max_v } else { f64::NAN }
            } else if a.cnt_v > 0 {
                a.sum_v / a.cnt_v as f64
            } else {
                f64::NAN
            };
            let centroid = if a.coord_n > 0 {
                Some((a.lon_sum / a.coord_n as f64, a.lat_sum / a.coord_n as f64))
            } else {
                None
            };
            grp_val.insert(gk, (a.lbl, vg, a.n_valv, a.ha_tot, centroid));
        }

        // Reemplazar métrica por válvula con el valor del grupo
        for m in &bundle.kmz_meta {
            if !m.es_valvula {
                continue;
            }
            let cod = m.codigo_norm.as_deref().unwrap_or("");
            if !ids_activos.contains(cod) {
                continue;
            }
            let gkey = make_grp_key(m, &cols_g_map);
            if let Some((glbl, vg, nv, ha_g, _)) = grp_val.get(&gkey) {
                let prev_extra = val_map
                    .get(cod)
                    .map(|x| x.extra.clone())
                    .unwrap_or_default();
                let new_extra = if prev_extra.is_empty() {
                    format!("<b>{}</b> · {} válv. · {} ha", glbl, nv, fmt_num(*ha_g, 1))
                } else {
                    format!(
                        "<b>{}</b> · {} válv. · {} ha<br><span style='color:#94A3B8;'>Válvula {}: {}</span>",
                        glbl, nv, fmt_num(*ha_g, 1), cod, prev_extra
                    )
                };
                val_map.insert(
                    cod.to_string(),
                    ValMetric {
                        valor: *vg,
                        dia: None,
                        cells: None,
                        extra: new_extra,
                    },
                );
            }
        }

        let grp_lbl_title = cols_g_map
            .iter()
            .map(|&d| if d == "Programa" { "Programa Comercial" } else { d })
            .collect::<Vec<_>>()
            .join(" + ");
        label = format!("{} · Por {}", label, grp_lbl_title);

        let dec_lbl = if unit == "kg/ha" { 0 } else { 1 };
        let mut grp_destrabe_tag: HashMap<String, String> = HashMap::new();
        if es_destrabe_cat {
            for m in &bundle.kmz_meta {
                if m.es_valvula {
                    let cod = m.codigo_norm.as_deref().unwrap_or("");
                    if ids_activos.contains(cod) {
                        if let Some((niv, _, sc)) = destrabe_nivel_por_cod.get(cod) {
                            let gk = make_grp_key(m, &cols_g_map);
                            let short_tag = match niv.as_str() {
                                "ROJA_NUEVO" => format!("Destrabe · {} pts", sc),
                                "ROJA_COLA" => format!("Cola · {} pts", sc),
                                "AMBAR" => format!("Ámbar · {} pts", sc),
                                "AZUL_SOBREPROY" => "Sobreproy.".to_string(),
                                _ => "Normal".to_string(),
                            };
                            grp_destrabe_tag.entry(gk).or_insert(short_tag);
                        }
                    }
                }
            }
        }
        let ckey = cols_g_map.join("|");
        if let Some(geom_entry) = bundle.group_geoms.get(&ckey) {
            let polys_act: Vec<serde_json::Value> = geom_entry
                .poly_features
                .iter()
                .filter(|ft| {
                    ft.get("properties")
                        .and_then(|p| p.get("grp_key"))
                        .and_then(|k| k.as_str())
                        .map_or(false, |k| grp_val.contains_key(k))
                })
                .cloned()
                .collect();

            let mut lbl_list: Vec<(f64, serde_json::Value)> = geom_entry
                .labels
                .iter()
                .filter_map(|lb| {
                    let (_, vg, _, ha_g, _) = grp_val.get(&lb.grp_key)?;
                    let val_txt = if es_destrabe_cat {
                        grp_destrabe_tag
                            .get(&lb.grp_key)
                            .cloned()
                            .unwrap_or_else(|| "Sin dato".to_string())
                    } else if vg.is_finite() {
                        format!("{} {}", fmt_num(*vg, dec_lbl), unit)
                    } else {
                        "Sin dato".to_string()
                    };
                    Some((
                        *ha_g,
                        json!({
                            "name": lb.grp_lbl,
                            "val_txt": val_txt,
                            "lng": lb.lng,
                            "lat": lb.lat
                        }),
                    ))
                })
                .collect();
            lbl_list.sort_by(|a, b| b.0.partial_cmp(&a.0).unwrap_or(std::cmp::Ordering::Equal));
            let labels_json: Vec<serde_json::Value> = lbl_list.into_iter().map(|(_, v)| v).collect();

            group_overlay = Some(json!({
                "polys": { "type": "FeatureCollection", "features": polys_act },
                "labels": labels_json
            }));
        } else {
            // Fallback sin macro-polígono precalculado: mostrar etiquetas en centroide del grupo
            let mut lbl_list: Vec<(f64, serde_json::Value)> = grp_val
                .values()
                .filter_map(|(glbl, vg, _, ha_g, cen)| {
                    let (lng, lat) = (*cen)?;
                    let val_txt = if vg.is_finite() {
                        format!("{} {}", fmt_num(*vg, dec_lbl), unit)
                    } else {
                        "Sin dato".to_string()
                    };
                    Some((
                        *ha_g,
                        json!({
                            "name": glbl,
                            "val_txt": val_txt,
                            "lng": lng,
                            "lat": lat
                        }),
                    ))
                })
                .collect();
            lbl_list.sort_by(|a, b| b.0.partial_cmp(&a.0).unwrap_or(std::cmp::Ordering::Equal));
            let labels_json: Vec<serde_json::Value> = lbl_list.into_iter().map(|(_, v)| v).collect();
            group_overlay = Some(json!({
                "polys": { "type": "FeatureCollection", "features": [] },
                "labels": labels_json
            }));
        }
    }

    // Min / Max de capa numérica sobre válvulas activas
    let mut vmin = f64::INFINITY;
    let mut vmax = f64::NEG_INFINITY;
    if !es_dia {
        for m in &bundle.kmz_meta {
            if m.es_valvula {
                if let Some(c) = &m.codigo_norm {
                    if ids_activos.contains(c) {
                        if let Some(vm) = val_map.get(c) {
                            if vm.valor.is_finite() {
                                vmin = vmin.min(vm.valor);
                                vmax = vmax.max(vm.valor);
                            }
                        }
                    }
                }
            }
        }
        if !vmin.is_finite() {
            vmin = 0.0;
            vmax = 100.0;
        }
        if (vmax - vmin).abs() < 1e-6 {
            vmax = vmin + 1.0;
        }
    }

    // Construir styles_map y focus_idxs
    let mut styles: HashMap<String, MapStyleEntry> = HashMap::new();
    let mut focus_idxs: Vec<String> = Vec::new();
    let mut any_dim = false;

    for m in &bundle.kmz_meta {
        let cod = m.codigo_norm.as_deref().unwrap_or("");
        let dim = m.es_valvula && !ids_activos.contains(cod);
        if dim {
            any_dim = true;
        } else if m.es_valvula {
            focus_idxs.push(m.idx.to_string());
        }

        let var_txt = m.variedad.as_deref().unwrap_or("—");
        let brd_txt = m.breeder.as_deref().unwrap_or("—");
        let ha_txt = fmt_num(m.area_ha.unwrap_or(0.0), 2);
        let vm = val_map.get(cod);

        if es_dia {
            let dia_opt = vm.and_then(|x| x.dia.as_deref());
            let (fill, op) = if !m.es_valvula || dim || dia_opt.is_none() {
                ("#CBD5E1".to_string(), 0.16)
            } else {
                (color_dia(dia_opt.unwrap()).to_string(), 0.82)
            };
            let extra_txt = vm
                .map(|x| x.extra.as_str())
                .unwrap_or("Sin actividad en esta semana");
            let html = format!(
                "<div style='font-weight:700;'>{} · {}</div><div style='color:#94A3B8;font-size:11px;'>{} · {} ha</div><div style='margin-top:3px;'>{}</div>",
                cod, var_txt, brd_txt, ha_txt, extra_txt
            );
            styles.insert(
                m.idx.to_string(),
                MapStyleEntry {
                    fill,
                    op,
                    dim,
                    hide: false,
                    cells: if m.es_valvula && !dim {
                        vm.and_then(|x| x.cells.clone())
                    } else {
                        None
                    },
                    html,
                },
            );
        } else if es_destrabe_cat {
            let (fill, op, val_txt) = if !m.es_valvula || dim {
                ("#E2E8F0".to_string(), 0.16, "Sin dato".to_string())
            } else if let Some((niv, niv_lbl, sc)) = destrabe_nivel_por_cod.get(cod) {
                let (col, alpha) = match niv.as_str() {
                    "ROJA_NUEVO" => ("#DC2626", 0.86),
                    "ROJA_COLA" => ("#EA580C", 0.84),
                    "AMBAR" => ("#F59E0B", 0.82),
                    "AZUL_SOBREPROY" => ("#2563EB", 0.84),
                    _ => ("#94A3B8", 0.42),
                };
                (col.to_string(), alpha, format!("{} ({} pts)", niv_lbl, sc))
            } else {
                ("#CBD5E1".to_string(), 0.22, "Sin dato".to_string())
            };
            let extra_html = vm
                .filter(|x| !x.extra.is_empty())
                .map(|x| format!("<div style='color:#CBD5E1;font-size:11px;margin-top:2px;'>{}</div>", x.extra))
                .unwrap_or_default();
            let html = format!(
                "<div style='font-weight:700;'>{} · {}</div><div style='margin-top:2px;'>Estado: <b>{}</b></div>{}",
                cod, var_txt, val_txt, extra_html
            );
            styles.insert(
                m.idx.to_string(),
                MapStyleEntry {
                    fill,
                    op,
                    dim,
                    hide: false,
                    cells: None,
                    html,
                },
            );
        } else {
            let (fill, op, val_txt) = if !m.es_valvula || dim {
                ("#E2E8F0".to_string(), 0.18, "Sin dato".to_string())
            } else if let Some(x) = vm {
                if x.valor.is_finite() {
                    (
                        interp_palette(palette, x.valor, vmin, vmax),
                        0.82,
                        format!("{} {}", fmt_num(x.valor, 1), unit),
                    )
                } else {
                    ("#CBD5E1".to_string(), 0.35, "Sin dato".to_string())
                }
            } else {
                ("#CBD5E1".to_string(), 0.35, "Sin dato".to_string())
            };
            let extra_html = vm
                .filter(|x| !x.extra.is_empty())
                .map(|x| format!("<div style='color:#CBD5E1;font-size:11px;margin-top:2px;'>{}</div>", x.extra))
                .unwrap_or_default();
            let html = format!(
                "<div style='font-weight:700;'>{} · {}</div><div style='margin-top:2px;'>{}: <b>{}</b></div>{}",
                cod, var_txt, label, val_txt, extra_html
            );
            styles.insert(
                m.idx.to_string(),
                MapStyleEntry {
                    fill,
                    op,
                    dim,
                    hide: false,
                    cells: None,
                    html,
                },
            );
        }
    }

    let legend = if es_dia {
        let items: Vec<_> = DIAS_ORDEN
            .iter()
            .map(|&d| json!({ "label": d, "color": color_dia(d) }))
            .collect();
        json!({ "type": "days", "title": label, "items": items })
    } else if es_destrabe_cat {
        json!({
            "type": "days",
            "title": label,
            "items": [
                { "label": "Roja — Destrabe Nuevo (Subproy.)", "color": "#DC2626" },
                { "label": "Roja — Cola (Ya cosechado)", "color": "#EA580C" },
                { "label": "Alerta Ámbar (Preventiva)", "color": "#F59E0B" },
                { "label": "Azul — Sobreproyección (Freno)", "color": "#2563EB" },
                { "label": "Normal", "color": "#94A3B8" }
            ]
        })
    } else {
        let pal_cols = match palette {
            "emerald" => vec!["#ECFDF5", "#34D399", "#065F46"],
            "blue" => vec!["#EFF6FF", "#60A5FA", "#1E3A8A"],
            "amber" => vec!["#FFFBEB", "#FBBF24", "#92400E"],
            "thermal" => vec!["#2563EB", "#FDE68A", "#DC2626"],
            "violet" => vec!["#F5F3FF", "#A78BFA", "#4C1D95"],
            _ => vec!["#ECFDF5", "#34D399", "#065F46"],
        };
        json!({
            "type": "scale",
            "title": label,
            "colors": pal_cols,
            "min": format!("{} {}", fmt_num(vmin, 1), unit),
            "max": format!("{} {}", fmt_num(vmax, 1), unit),
        })
    };

    let barra_dias = if es_dia {
        DIAS_ORDEN
            .iter()
            .enumerate()
            .map(|(i, &d)| {
                let (kg, ha, ref vset) = dias_agg_full[i];
                DiaBadge {
                    dia: d.to_string(),
                    color: color_dia(d).to_string(),
                    kg,
                    ha,
                    n_valvulas: vset.len(),
                    es_proyectado: modo_ruta == "proyectada" && i >= cutoff_idx,
                    es_campo: dias_es_campo[i],
                }
            })
            .collect()
    } else if es_destrabe_cat {
        vec![
            DiaBadge { dia: "Destrabe Nuevo".into(), color: "#DC2626".into(), kg: -1.0, ha: 0.0, n_valvulas: destrabe_turnos_count.get("ROJA_NUEVO").copied().unwrap_or(0), es_proyectado: false, es_campo: false },
            DiaBadge { dia: "Roja Cola".into(), color: "#EA580C".into(), kg: -1.0, ha: 0.0, n_valvulas: destrabe_turnos_count.get("ROJA_COLA").copied().unwrap_or(0), es_proyectado: false, es_campo: false },
            DiaBadge { dia: "Alerta Ámbar".into(), color: "#F59E0B".into(), kg: -1.0, ha: 0.0, n_valvulas: destrabe_turnos_count.get("AMBAR").copied().unwrap_or(0), es_proyectado: false, es_campo: false },
            DiaBadge { dia: "Sobreproyección".into(), color: "#2563EB".into(), kg: -1.0, ha: 0.0, n_valvulas: destrabe_turnos_count.get("AZUL_SOBREPROY").copied().unwrap_or(0), es_proyectado: false, es_campo: false },
            DiaBadge { dia: "Normal".into(), color: "#94A3B8".into(), kg: -1.0, ha: 0.0, n_valvulas: destrabe_turnos_count.get("NORMAL").copied().unwrap_or(0), es_proyectado: false, es_campo: false },
        ]
    } else {
        Vec::new()
    };

    // 4. Mini curva semanal (Últimas 10 semanas)
    let mut real_sem: HashMap<i32, f64> = HashMap::new();
    for r in &bundle.cosecha {
        if r.campana == Some(2026)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            if let Some(sw) = r.semana {
                *real_sem.entry(sw).or_insert(0.0) += r.kg_total.unwrap_or(0.0) / 1000.0;
            }
        }
    }
    let mut proy_sem: HashMap<i32, f64> = HashMap::new();
    for r in &bundle.proyecciones {
        if r.campana == Some(2026)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad)
        {
            if let Some(sw) = r.semana {
                *proy_sem.entry(sw).or_insert(0.0) += r.kg_proy.unwrap_or(0.0) / 1000.0;
            }
        }
    }
    let mut sems_all: HashSet<i32> = real_sem.keys().copied().collect();
    sems_all.extend(proy_sem.keys().copied());
    let mut sems_vec: Vec<i32> = sems_all.into_iter().collect();
    sems_vec.sort_by_key(|&s| orden_semana_campana(s));
    if sems_vec.len() > 10 {
        sems_vec = sems_vec.split_off(sems_vec.len() - 10);
    }

    let mini_curva: Vec<MiniCurvaPoint> = sems_vec
        .into_iter()
        .map(|sw| {
            let esc_sw = compute_escenarios_semana(bundle, f, sw, proy_sem.get(&sw).copied().unwrap_or(0.0) * 1000.0);
            MiniCurvaPoint {
                semana: sw,
                label: format!("S{}", sw),
                proy_t: proy_sem.get(&sw).copied(),
                real_t: real_sem.get(&sw).copied(),
                aj_t: esc_sw.first().map(|e| e.total_ajustado_kg / 1000.0),
            }
        })
        .collect();

    ResumenViewResponse {
        kpis,
        barra_dias,
        dia_comparativo,
        map_payload: MapPayload {
            use_cells: es_dia,
            styles,
            legend,
            focus_idxs: if any_dim { focus_idxs } else { Vec::new() },
            group_overlay,
        },
        escenarios,
        mini_curva,
        compute_ms: t0.elapsed().as_millis(),
    }
}

pub fn compute_valvula_detail(
    bundle: &DashboardBundle,
    f: &FilterState,
    codigo_norm: &str,
) -> Result<ValvulaDetail, String> {
    let sem = f.semana.or(bundle.meta.semana_actual).unwrap_or(1);
    let hit = bundle
        .kmz_meta
        .iter()
        .find(|m| m.es_valvula && m.codigo_norm.as_deref() == Some(codigo_norm))
        .ok_or_else(|| format!("Válvula {} no encontrada", codigo_norm))?;

    let modulo = hit.modulo.clone().unwrap_or_default();
    let turno = hit.turno.clone().unwrap_or_default();
    let area_ha = hit.area_ha.unwrap_or(0.0);

    let proy_tur: f64 = bundle
        .proyecciones
        .iter()
        .filter(|r| {
            r.campana == Some(2026)
                && r.semana == Some(sem)
                && r.modulo.as_deref() == Some(modulo.as_str())
                && r.turno.as_deref() == Some(turno.as_str())
        })
        .map(|r| r.kg_proy.unwrap_or(0.0))
        .sum();

    let mut seen_t: HashSet<String> = HashSet::new();
    let mut ha_tur = 0.0_f64;
    for m in &bundle.kmz_meta {
        if m.es_valvula
            && m.modulo.as_deref() == Some(modulo.as_str())
            && m.turno.as_deref() == Some(turno.as_str())
        {
            if let Some(c) = &m.codigo_norm {
                if seen_t.insert(c.clone()) {
                    ha_tur += m.area_ha.unwrap_or(0.0);
                }
            }
        }
    }
    let kg_proy = if area_ha > 0.0 && ha_tur > 0.0 {
        proy_tur * (area_ha / ha_tur)
    } else {
        proy_tur
    };

    let mut kg_real = 0.0_f64;
    let mut avance_pct = 0.0_f64;
    for r in &bundle.conciliacion {
        if r.semana == Some(sem) && r.codigo_norm.as_deref() == Some(codigo_norm) {
            kg_real += r.kg_sap.unwrap_or(0.0);
            avance_pct = avance_pct.max(r.avance_pct.unwrap_or(0.0));
        }
    }

    let max_sem_cnt = bundle
        .conteo
        .iter()
        .filter(|r| {
            r.campana == Some(2026)
                && r.semana.unwrap_or(999) <= sem
                && r.codigo_norm.as_deref() == Some(codigo_norm)
        })
        .filter_map(|r| r.semana)
        .max();
    let flor_pl = max_sem_cnt.and_then(|us| {
        let vals: Vec<f64> = bundle
            .conteo
            .iter()
            .filter(|r| {
                r.campana == Some(2026)
                    && r.semana == Some(us)
                    && r.codigo_norm.as_deref() == Some(codigo_norm)
            })
            .filter_map(|r| r.total_floral_pl)
            .collect();
        if vals.is_empty() {
            None
        } else {
            Some(vals.iter().sum::<f64>() / vals.len() as f64)
        }
    });

    let mut aj_map: HashMap<String, (String, String, f64)> = HashMap::new();
    for r in &bundle.ajustes_valvula {
        if r.campana == Some(2026)
            && r.semana == Some(sem)
            && r.codigo_norm.as_deref() == Some(codigo_norm)
        {
            if let Some(eid) = &r.escenario_id {
                let nom = r.escenario_nombre.clone().unwrap_or_else(|| eid.clone());
                let fe = norm_ts_key(r.fecha_ajuste_esc.as_deref().unwrap_or_default());
                let e = aj_map.entry(eid.clone()).or_insert((nom, fe.clone(), 0.0));
                if fe > e.1 {
                    e.1 = fe;
                }
                e.2 += r.kg_asignado.unwrap_or(0.0);
            }
        }
    }

    let mut ajustes_with_ts: Vec<(String, ValvulaAjusteItem)> = aj_map
        .into_values()
        .map(|(nom, fe, kg_pend)| {
            let total_est = kg_real + kg_pend;
            let diff_pct = if kg_proy > 0.0 {
                Some(((total_est - kg_proy) / kg_proy) * 100.0)
            } else {
                None
            };
            (
                fe.clone(),
                ValvulaAjusteItem {
                    escenario_nombre: nom,
                    fecha: format_short_fecha(&fe),
                    kg_pend,
                    total_est,
                    diff_pct,
                },
            )
        })
        .collect();
    ajustes_with_ts.sort_by(|a, b| b.0.cmp(&a.0));
    let ajustes: Vec<ValvulaAjusteItem> = ajustes_with_ts.into_iter().map(|(_, x)| x).collect();

    Ok(ValvulaDetail {
        id: codigo_norm.to_string(),
        modulo,
        turno,
        valvula: hit.valvula.clone().unwrap_or_default(),
        variedad: hit.variedad.clone().unwrap_or_else(|| "—".to_string()),
        breeder: hit.breeder.clone().unwrap_or_else(|| "—".to_string()),
        area_ha,
        kg_proy,
        kg_real,
        avance_pct,
        flor_pl,
        ajustes,
    })
}
