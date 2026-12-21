use std::collections::{HashMap, HashSet};

use chrono::{Datelike, Local};

use crate::models::{
    BundleRoot, ConciliacionKpis, ConciliacionRow, ConciliacionViewResponse, FilterState,
    RutaValvulaDto, RutaViewResponse, UserState,
};
use crate::norm::{
    clasificar_programa_comercial, cumple_filtro_breeder, dia_index, expandir_grupos_modulos,
    inferir_tipo_modulo, limpiar_variedad, modulo_base_str, normalizar_modulo_acp,
    normalizar_sector_acp, turno_base_str, DIAS_SEMANA,
};

/// Construye el código normalizado exacto que usa el KMZ (M9.1/9.2, M11.1/11.2, M13.1/13.2, M14.1/14.2)
/// para garantizar cruce 100% entre SAP, Rutas de Campo, Ajuste de Válvulas y kmz_wgs84.geojson.
pub fn build_codigo_kmz(modulo: &str, turno: &str, valvula: &str) -> String {
    let mb = modulo_base_str(modulo);
    let t = turno_base_str(turno);
    let v = turno_base_str(valvula);
    let t_num = t.parse::<i32>().unwrap_or(0);
    let mod_kmz = match mb.as_str() {
        "9" if (1..=11).contains(&t_num) => "9.2",
        "9" if t_num >= 12 => "9.1",
        "11" if (1..=12).contains(&t_num) => "11.1",
        "11" if t_num >= 13 => "11.2",
        "13" if (1..=9).contains(&t_num) => "13.1",
        "13" if t_num >= 10 => "13.2",
        "14" if (1..=8).contains(&t_num) => "14.1",
        "14" if t_num >= 9 => "14.2",
        _ => modulo.trim(),
    };
    format!("M{}-T{}-V{}", mod_kmz, t, v)
}

pub fn norm_codigo_kmz_str(raw: &str, modulo: &str, turno: &str, valvula: &str) -> String {
    let up = raw.trim().to_uppercase().replace('_', "-");
    let parts: Vec<&str> = up.split('-').collect();
    if parts.len() == 3
        && parts[0].starts_with('M')
        && parts[1].starts_with('T')
        && parts[2].starts_with('V')
    {
        let m = parts[0].trim_start_matches('M');
        let t = parts[1].trim_start_matches('T');
        let v = parts[2].trim_start_matches('V');
        return build_codigo_kmz(m, t, v);
    }
    if !modulo.trim().is_empty() && !turno.trim().is_empty() && !valvula.trim().is_empty() {
        return build_codigo_kmz(modulo, turno, valvula);
    }
    up
}

fn format_dias_str(vals: &[f64; 6], sufijo: &str) -> String {
    let mut parts = Vec::new();
    for i in 0..6 {
        if vals[i] > 0.0 {
            parts.push(format!("{} ({:.1}{})", DIAS_SEMANA[i], vals[i], sufijo));
        }
    }
    if parts.is_empty() {
        "-".to_string()
    } else {
        parts.join(", ")
    }
}

/// Resultado de reconciliación Campo vs SAP a nivel válvula (1:1 con `obtener_cosecha_conciliada_semana` de app.R)
#[derive(Debug, Clone)]
pub struct ConcilValv {
    pub codigo_norm: String,
    pub codigo_raw: String,
    pub sector: String,
    pub modulo: String,
    pub turno: String,
    pub valvula: String,
    pub variedad: String,
    pub area_ha: f64,
    pub ha_rc: [f64; 6],
    pub ha_rc_1ra: [f64; 6],
    pub ha_rc_2da: [f64; 6],
    pub kg_prog_rc: [f64; 6],
    pub cells_str: String,
    pub kg_sap: [f64; 6],
    pub kg_rec: [f64; 6],
    pub kg_rec_1ra: f64,
    pub kg_rec_2da: f64,
    pub kg_sr: [f64; 6],
    pub kg_sin_ruta: f64,
    pub kg_desfase: f64,
    pub tiene_campo: bool,
    pub tiene_sap: bool,
    pub es_valido_operativo: bool,
    pub estado: String,
    pub diagnostico: String,
}

/// Port exacto de `obtener_cosecha_conciliada_semana` (app.R líneas 2261–2717).
/// Si `pasada_filtro` es "1" o "2", filtra campo y SAP por esa pasada; si es "" o "todas", usa todas.
pub fn conciliar_semana(
    bundle: &BundleRoot,
    camp: &str,
    sem: i32,
    pasada_filtro: &str,
) -> Vec<ConcilValv> {
    let es_camp_2026 = camp.contains("2026") || camp.starts_with("26");
    let pasada_str = match pasada_filtro.trim() {
        "1" => "1",
        "2" => "2",
        _ => "Todas",
    };

    let now = Local::now();
    let sem_actual = now.iso_week().week() as i32;
    let wday_hoy = now.weekday().num_days_from_monday() as usize; // 0=Lun..5=Sab, 6=Dom
    let es_semana_actual = es_camp_2026 && sem == sem_actual;

    // Días cerrados: si es semana actual, días estrictamente anteriores a hoy (0..wday_hoy).
    // Si es semana pasada (o campaña histórica), todos los días 0..6 están cerrados.
    let mut dia_cerrado = [false; 6];
    if es_semana_actual {
        for d in 0..wday_hoy.min(6) {
            dia_cerrado[d] = true;
        }
    } else if !es_camp_2026 || sem < sem_actual {
        dia_cerrado = [true; 6];
    }

    // Catastro de válvulas
    struct CatMeta {
        codigo: String,
        sector: String,
        modulo: String,
        turno: String,
        valvula: String,
        variedad: String,
        area: f64,
    }
    let mut catastro: HashMap<String, CatMeta> = HashMap::new();
    for v in &bundle.valvulas {
        let cn = norm_codigo_kmz_str(
            if !v.codigo_norm.is_empty() {
                &v.codigo_norm
            } else {
                &v.codigo
            },
            &v.modulo,
            &v.turno,
            &v.valvula,
        );
        let m = normalizar_modulo_acp(&v.modulo, &v.turno, camp);
        let t = turno_base_str(&v.turno);
        catastro.entry(cn).or_insert_with(|| CatMeta {
            codigo: v.codigo.clone(),
            sector: normalizar_sector_acp(&v.sector, &m),
            modulo: m,
            turno: t,
            valvula: turno_base_str(&v.valvula),
            variedad: limpiar_variedad(&v.variedad),
            area: v.area,
        });
    }

    // 1. Rutas de campo de la semana S (excluyendo Rectificacion, deduplicando por id+Tipo_Registro+Num_Pasada conservando la última fila)
    let mut valvs_dias_p2: [HashSet<String>; 6] = Default::default();
    let mut dedup_rutas: HashMap<(String, String, i32), usize> = HashMap::new();
    for (idx, r) in bundle.rutas.iter().enumerate() {
        if r.campana != camp || r.semana != sem {
            continue;
        }
        if r.tipo_registro.eq_ignore_ascii_case("rectificacion") {
            continue;
        }
        let raw_c = if !r.codigo_norm.trim().is_empty() {
            &r.codigo_norm
        } else {
            &r.codigo
        };
        let cn = norm_codigo_kmz_str(raw_c, &r.modulo, &r.turno, "");
        if cn.is_empty() {
            continue;
        }
        let key_id = if !r.id.trim().is_empty() {
            r.id.clone()
        } else {
            cn.clone()
        };
        dedup_rutas.insert((key_id, r.tipo_registro.clone(), r.num_pasada), idx);
    }

    let mut rc_ha: HashMap<String, [f64; 6]> = HashMap::new();
    let mut rc_ha_1ra: HashMap<String, [f64; 6]> = HashMap::new();
    let mut rc_ha_2da: HashMap<String, [f64; 6]> = HashMap::new();
    let mut rc_kg: HashMap<String, [f64; 6]> = HashMap::new();
    let mut rc_cells: HashMap<String, String> = HashMap::new();
    let mut rc_meta: HashMap<String, (String, String, String, String, f64)> = HashMap::new();

    for &idx in dedup_rutas.values() {
        let r = &bundle.rutas[idx];
        let raw_c = if !r.codigo_norm.trim().is_empty() {
            &r.codigo_norm
        } else {
            &r.codigo
        };
        let cn = norm_codigo_kmz_str(raw_c, &r.modulo, &r.turno, "");
        let hd = [
            r.ha_lunes,
            r.ha_martes,
            r.ha_miercoles,
            r.ha_jueves,
            r.ha_viernes,
            r.ha_sabado,
        ];
        let kd = [
            r.kg_lunes,
            r.kg_martes,
            r.kg_miercoles,
            r.kg_jueves,
            r.kg_viernes,
            r.kg_sabado,
        ];

        if r.num_pasada == 2 {
            for d in 0..6 {
                if hd[d] > 0.0 {
                    valvs_dias_p2[d].insert(cn.clone());
                }
            }
        }

        if pasada_str == "1" && r.num_pasada != 1 {
            continue;
        }
        if pasada_str == "2" && r.num_pasada != 2 {
            continue;
        }

        let tot_h: f64 = hd.iter().sum();
        if tot_h <= 0.0001 {
            continue;
        }

        let eh = rc_ha.entry(cn.clone()).or_insert([0.0; 6]);
        let eh1 = rc_ha_1ra.entry(cn.clone()).or_insert([0.0; 6]);
        let eh2 = rc_ha_2da.entry(cn.clone()).or_insert([0.0; 6]);
        let ek = rc_kg.entry(cn.clone()).or_insert([0.0; 6]);
        for d in 0..6 {
            eh[d] += hd[d];
            if r.num_pasada == 2 {
                eh2[d] += hd[d];
            } else {
                eh1[d] += hd[d];
            }
            ek[d] += kd[d];
        }
        if !r.cells_str.trim().is_empty() {
            rc_cells
                .entry(cn.clone())
                .or_insert_with(|| r.cells_str.clone());
        }
        let m = normalizar_modulo_acp(&r.modulo, &r.turno, camp);
        let t = turno_base_str(&r.turno);
        rc_meta.entry(cn).or_insert_with(|| {
            (
                normalizar_sector_acp(&r.sector, &m),
                m,
                t,
                limpiar_variedad(&r.variedad),
                r.area,
            )
        });
    }

    // 2. SAP oficial por válvula: usar `df_hist_oficial_wide` para campaña 2026 (igual que app.R)
    //    y fallback a `df_cosecha` si `hist_oficial` no tiene filas para esa semana/campaña.
    let mut sap_kg: HashMap<String, [f64; 6]> = HashMap::new();
    let mut sap_var: HashMap<String, String> = HashMap::new();
    let mut sap_meta: HashMap<String, (String, String, String, String, f64)> = HashMap::new();

    let mut used_hist = false;
    if es_camp_2026 && !bundle.hist_oficial.is_empty() {
        for h in &bundle.hist_oficial {
            if h.semana != sem {
                continue;
            }
            if !h.campana.is_empty() && h.campana != camp {
                continue;
            }
            used_hist = true;
            let cn = norm_codigo_kmz_str(&h.codigo_valv, &h.modulo, &h.turno, "");
            if cn.is_empty() {
                continue;
            }
            let mut kd = [
                h.kg_lunes,
                h.kg_martes,
                h.kg_miercoles,
                h.kg_jueves,
                h.kg_viernes,
                h.kg_sabado,
            ];
            if pasada_str == "2" {
                for d in 0..6 {
                    if !valvs_dias_p2[d].contains(&cn) {
                        kd[d] = 0.0;
                    }
                }
            } else if pasada_str == "1" {
                for d in 0..6 {
                    if valvs_dias_p2[d].contains(&cn) {
                        kd[d] = 0.0;
                    }
                }
            }
            let tot: f64 = kd.iter().sum();
            if tot <= 0.0 {
                continue;
            }
            let e = sap_kg.entry(cn.clone()).or_insert([0.0; 6]);
            for d in 0..6 {
                e[d] += kd[d];
            }
            let var = limpiar_variedad(&h.variedad);
            if !var.is_empty() {
                sap_var.entry(cn.clone()).or_insert_with(|| var.clone());
            }
            let m = normalizar_modulo_acp(&h.modulo, &h.turno, camp);
            let t = turno_base_str(&h.turno);
            sap_meta.entry(cn).or_insert_with(|| {
                (
                    normalizar_sector_acp(&h.sector, &m),
                    m,
                    t,
                    var,
                    h.area_ha,
                )
            });
        }
    }

    if !used_hist {
        for c in &bundle.cosecha {
            if c.campana != camp || c.semana != sem || c.es_testblock || c.kg_total <= 0.0 {
                continue;
            }
            let cn = build_codigo_kmz(&c.modulo, &c.turno, &c.valvula);
            let d_idx = if c.wday_idx >= 1 && c.wday_idx <= 6 {
                (c.wday_idx - 1) as usize
            } else {
                dia_index(&c.dia_sem).unwrap_or(0)
            };
            if pasada_str == "2" && !valvs_dias_p2[d_idx].contains(&cn) {
                continue;
            }
            if pasada_str == "1" && valvs_dias_p2[d_idx].contains(&cn) {
                continue;
            }
            sap_kg.entry(cn.clone()).or_insert([0.0; 6])[d_idx] += c.kg_total;
            let var = limpiar_variedad(&c.variedad);
            if !var.is_empty() {
                sap_var.entry(cn.clone()).or_insert_with(|| var.clone());
            }
            let m = normalizar_modulo_acp(&c.modulo, &c.turno, camp);
            let t = turno_base_str(&c.turno);
            sap_meta.entry(cn).or_insert_with(|| {
                (
                    normalizar_sector_acp(&c.sector, &m),
                    m,
                    t,
                    var,
                    c.area,
                )
            });
        }
    }

    // 3. Unión de códigos (campo U sap)
    let mut todos: HashSet<String> = HashSet::new();
    for k in rc_ha.keys() {
        todos.insert(k.clone());
    }
    for k in sap_kg.keys() {
        todos.insert(k.clone());
    }

    let mut out = Vec::with_capacity(todos.len());
    for cn in todos {
        let ha_d = rc_ha.get(&cn).copied().unwrap_or([0.0; 6]);
        let ha1_d = rc_ha_1ra.get(&cn).copied().unwrap_or([0.0; 6]);
        let ha2_d = rc_ha_2da.get(&cn).copied().unwrap_or([0.0; 6]);
        let kg_p = rc_kg.get(&cn).copied().unwrap_or([0.0; 6]);
        let sap_d = sap_kg.get(&cn).copied().unwrap_or([0.0; 6]);

        let ha_tot: f64 = ha_d.iter().sum();
        let sap_tot: f64 = sap_d.iter().sum();
        let tiene_campo = ha_tot > 0.0001;
        let tiene_sap = sap_tot > 0.0001;

        let (codigo_raw, sector, modulo, turno, valvula, variedad, area_ha) =
            if let Some(cat) = catastro.get(&cn) {
                let var = sap_var
                    .get(&cn)
                    .filter(|s| !s.is_empty())
                    .cloned()
                    .unwrap_or_else(|| cat.variedad.clone());
                (
                    cat.codigo.clone(),
                    cat.sector.clone(),
                    cat.modulo.clone(),
                    cat.turno.clone(),
                    cat.valvula.clone(),
                    var,
                    cat.area,
                )
            } else if let Some((s, m, t, v, a)) = sap_meta.get(&cn).or_else(|| rc_meta.get(&cn)) {
                let vnum = cn
                    .split('-')
                    .nth(2)
                    .map(|x| turno_base_str(x.trim_start_matches('V')))
                    .unwrap_or_default();
                (cn.clone(), s.clone(), m.clone(), t.clone(), vnum, v.clone(), *a)
            } else {
                let parts: Vec<&str> = cn.split('-').collect();
                let m = parts
                    .first()
                    .map(|x| x.trim_start_matches('M').to_string())
                    .unwrap_or_default();
                let t = parts
                    .get(1)
                    .map(|x| turno_base_str(x.trim_start_matches('T')))
                    .unwrap_or_default();
                let vnum = parts
                    .get(2)
                    .map(|x| turno_base_str(x.trim_start_matches('V')))
                    .unwrap_or_default();
                let m_norm = normalizar_modulo_acp(&m, &t, camp);
                (
                    cn.clone(),
                    normalizar_sector_acp("", &m_norm),
                    m_norm,
                    t,
                    vnum,
                    sap_var.get(&cn).cloned().unwrap_or_else(|| "DESCONOCIDA".to_string()),
                    0.0,
                )
            };

        let mut kg_rec = sap_d;
        let mut kg_sr = [0.0; 6];
        let mut kg_sin_ruta = 0.0;
        let mut kg_desfase = 0.0;
        let es_valido_operativo: bool;
        let estado: String;
        let diagnostico: String;

        if !tiene_campo && tiene_sap {
            // REGLA 1: SAP sin Ruta total
            estado = "Kilos SAP sin Ruta".to_string();
            diagnostico = format!(
                "Pesado en SAP ({:.0} kg), pero no programado en ruta de campo. Excluido de mapa y cálculos.",
                sap_tot
            );
            es_valido_operativo = false;
            kg_sin_ruta = sap_tot;
            kg_sr = sap_d;
            kg_rec = [0.0; 6];
        } else if tiene_campo && !tiene_sap {
            // REGLA 3: Ruta sin Kilos en SAP
            let dias_c: Vec<usize> = (0..6).filter(|&d| ha_d[d] > 0.0).collect();
            let tiene_previos = dias_c.iter().any(|&d| dia_cerrado[d]);
            let dias_txt: Vec<&str> = dias_c.iter().map(|&d| DIAS_SEMANA[d]).collect();
            if es_semana_actual && !tiene_previos {
                estado = "Cosecha Hoy (D+1)".to_string();
                diagnostico = format!(
                    "Cosechado hoy ({}) en campo. Pendiente de recepción en balanza de packing mañana.",
                    dias_txt.join(", ")
                );
            } else {
                estado = "Ruta sin Kilos SAP".to_string();
                diagnostico = format!(
                    "Cosechado en campo [{}], 0 kg en SAP tras cierre.",
                    dias_txt.join(", ")
                );
            }
            es_valido_operativo = true;
            kg_rec = [0.0; 6];
        } else if tiene_campo && tiene_sap {
            // REGLA 2: Desfase de Día y Kilos sin Ruta en días cerrados
            let mut dias_match = Vec::new();
            let mut dias_desfase = Vec::new();
            let mut dias_sin_r = Vec::new();

            for d in 0..6 {
                if !dia_cerrado[d] || sap_d[d] <= 0.0 {
                    continue;
                }
                if ha_d[d] > 0.0 {
                    dias_match.push(d);
                } else if d > 0 && dia_cerrado[d - 1] && ha_d[d - 1] > 0.0 {
                    dias_desfase.push(d);
                    kg_desfase += sap_d[d];
                } else {
                    dias_sin_r.push(d);
                    kg_sin_ruta += sap_d[d];
                }
            }

            for &d in &dias_sin_r {
                kg_rec[d] = 0.0;
                kg_sr[d] = sap_d[d];
            }
            for &d in &dias_desfase {
                kg_rec[d] = 0.0;
                kg_rec[d - 1] += sap_d[d];
            }

            let tot_rec: f64 = kg_rec.iter().sum();
            if !dias_sin_r.is_empty() {
                let d_txt: Vec<&str> = dias_sin_r.iter().map(|&d| DIAS_SEMANA[d]).collect();
                estado = "Kilos SAP sin Ruta".to_string();
                diagnostico = format!(
                    "Pesado en SAP sin ruta en campo en [{}] ({:.0} kg).",
                    d_txt.join(", "),
                    kg_sin_ruta
                );
                let tiene_otro_campo = (0..6).any(|d| !dias_sin_r.contains(&d) && ha_d[d] > 0.0);
                es_valido_operativo = tot_rec > 0.0 || tiene_otro_campo;
            } else if !dias_desfase.is_empty() {
                let d_txt: Vec<&str> = dias_desfase.iter().map(|&d| DIAS_SEMANA[d]).collect();
                estado = "Desfase Reasignado".to_string();
                diagnostico = format!(
                    "Desfase de {:.0} kg en [{}] reasignado por coincidencia con ruta de campo previa.",
                    kg_desfase,
                    d_txt.join(", ")
                );
                es_valido_operativo = true;
            } else if !dias_match.is_empty() || !es_semana_actual {
                estado = "Conciliado OK".to_string();
                diagnostico = "Campo y SAP coinciden plenamente en válvula y días.".to_string();
                es_valido_operativo = true;
            } else {
                // Semana actual con SAP hoy/en día abierto
                estado = "Conciliado OK".to_string();
                diagnostico = "Cosecha en curso conciliada.".to_string();
                es_valido_operativo = true;
            }
        } else {
            continue;
        }

        // Split 1ª vs 2ª pasada sobre kg_rec
        let mut kg_rec_1ra = 0.0;
        let mut kg_rec_2da = 0.0;
        for d in 0..6 {
            if kg_rec[d] > 0.0 {
                if valvs_dias_p2[d].contains(&cn) {
                    kg_rec_2da += kg_rec[d];
                } else {
                    kg_rec_1ra += kg_rec[d];
                }
            }
        }

        out.push(ConcilValv {
            codigo_norm: cn.clone(),
            codigo_raw,
            sector,
            modulo,
            turno,
            valvula,
            variedad,
            area_ha,
            ha_rc: ha_d,
            ha_rc_1ra: ha1_d,
            ha_rc_2da: ha2_d,
            kg_prog_rc: kg_p,
            cells_str: rc_cells.get(&cn).cloned().unwrap_or_default(),
            kg_sap: sap_d,
            kg_rec,
            kg_rec_1ra,
            kg_rec_2da,
            kg_sr,
            kg_sin_ruta: (kg_sin_ruta * 100.0).round() / 100.0,
            kg_desfase: (kg_desfase * 100.0).round() / 100.0,
            tiene_campo,
            tiene_sap,
            es_valido_operativo,
            estado,
            diagnostico,
        });
    }

    out
}

pub fn build_rutas_and_conciliacion(
    bundle: &BundleRoot,
    state: &UserState,
    filters: &FilterState,
) -> (RutaViewResponse, ConciliacionViewResponse) {
    let camp = &filters.campana;
    let sem = filters.semana;
    let mods_grupo = expandir_grupos_modulos(&filters.grupo);
    let pasada_f = filters.pasada.as_str(); // "1" | "2" | "todas" | ""
    let modo_ajustado = filters.modo_vista.eq_ignore_ascii_case("ajustado");

    let pass_filter = |m: &str, t: &str, v: &str| -> bool {
        let tipo = inferir_tipo_modulo(m, "");
        let prog = clasificar_programa_comercial(v, &tipo, m);
        if !cumple_filtro_breeder(&prog, &filters.breeder) {
            return false;
        }
        let mb = modulo_base_str(m);
        if !mods_grupo.is_empty() && !mods_grupo.contains(m) && !mods_grupo.contains(&mb) {
            return false;
        }
        if !filters.modulo.is_empty()
            && !filters
                .modulo
                .iter()
                .any(|x| x == m || modulo_base_str(x) == mb)
        {
            return false;
        }
        if !filters.turno.is_empty() && !filters.turno.iter().any(|x| turno_base_str(x) == t) {
            return false;
        }
        if !filters.variedad.is_empty()
            && !filters.variedad.iter().any(|x| limpiar_variedad(x) == v)
        {
            return false;
        }
        true
    };

    let concil_list = conciliar_semana(bundle, camp, sem, pasada_f);
    let mut concil_map: HashMap<String, ConcilValv> = HashMap::new();
    for c in concil_list {
        concil_map.insert(c.codigo_norm.clone(), c);
    }

    // Mapa maestro de todas las válvulas (para que el mapa KMZ muestre también las sin actividad)
    struct ValvMeta {
        codigo: String,
        sector: String,
        modulo: String,
        turno: String,
        variedad: String,
        area: f64,
    }
    let mut valv_meta: HashMap<String, ValvMeta> = HashMap::new();
    for v in &bundle.valvulas {
        let m = normalizar_modulo_acp(&v.modulo, &v.turno, camp);
        let t = turno_base_str(&v.turno);
        let var = limpiar_variedad(&v.variedad);
        let cn = norm_codigo_kmz_str(&v.codigo_norm, &v.modulo, &v.turno, &v.valvula);
        valv_meta.insert(
            cn,
            ValvMeta {
                codigo: v.codigo.clone(),
                sector: normalizar_sector_acp(&v.sector, &m),
                modulo: m,
                turno: t,
                variedad: var,
                area: v.area,
            },
        );
    }
    for (cn, c) in &concil_map {
        valv_meta.entry(cn.clone()).or_insert_with(|| ValvMeta {
            codigo: c.codigo_raw.clone(),
            sector: c.sector.clone(),
            modulo: c.modulo.clone(),
            turno: c.turno.clone(),
            variedad: c.variedad.clone(),
            area: c.area_ha,
        });
    }

    // Asignaciones de ajuste_valvulas en Vista "Ajustado"
    let mut aj_ha: HashMap<String, [f64; 6]> = HashMap::new();
    let mut aj_kg: HashMap<String, [f64; 6]> = HashMap::new();
    if modo_ajustado {
        for av in &state.ajuste_valvulas {
            if av.campana != *camp || av.semana != sem {
                continue;
            }
            if pasada_f == "1" && av.num_pasada != 1 {
                continue;
            }
            if pasada_f == "2" && av.num_pasada != 2 {
                continue;
            }
            if let Some(d_idx) = dia_index(&av.dia_asignado) {
                let cn = norm_codigo_kmz_str(&av.codigo, &av.modulo, &av.turno, "");
                if cn.is_empty() {
                    continue;
                }
                aj_ha.entry(cn.clone()).or_insert([0.0; 6])[d_idx] += av.ha_asignada;
                aj_kg.entry(cn).or_insert([0.0; 6])[d_idx] += av.kg_asignado;
            }
        }
    }

    let mut ruta_valvs = Vec::new();
    let mut concil_rows = Vec::new();
    let mut kpis_c = ConciliacionKpis {
        total: 0,
        conciliado_ok: 0,
        ruta_sin_sap: 0,
        ha_sin_sap: 0.0,
        sap_sin_ruta: 0,
        kg_sin_ruta: 0.0,
        desfase_dia: 0,
        en_proceso_d1: 0,
        ha_en_proceso: 0.0,
    };

    let mut ha_programada_tot = 0.0;
    let mut kg_sap_tot = 0.0;
    let mut valvs_prog = 0usize;
    let mut dia_totales_ha = [0.0; 6];
    let mut dia_totales_kg = [0.0; 6];

    for (cn, meta) in &valv_meta {
        if !pass_filter(&meta.modulo, &meta.turno, &meta.variedad) {
            continue;
        }

        let c_opt = concil_map.get(cn);
        let mut ha_d = c_opt.map(|c| c.ha_rc).unwrap_or([0.0; 6]);
        let mut kg_d = c_opt.map(|c| c.kg_rec).unwrap_or([0.0; 6]);
        let sap_d = c_opt.map(|c| c.kg_sap).unwrap_or([0.0; 6]);
        let cells_str = c_opt.map(|c| c.cells_str.clone()).unwrap_or_default();

        if modo_ajustado {
            if let Some(ah) = aj_ha.get(cn) {
                let ak = aj_kg.get(cn).copied().unwrap_or([0.0; 6]);
                for d in 0..6 {
                    if ah[d] > 0.0 && ha_d[d] <= 0.0 {
                        ha_d[d] = ah[d];
                        kg_d[d] = ak[d];
                    }
                }
            }
        }

        let ha_tot: f64 = ha_d.iter().sum();
        let kg_tot: f64 = kg_d.iter().sum();
        let sap_tot: f64 = sap_d.iter().sum();
        let estado = c_opt
            .map(|c| c.estado.clone())
            .unwrap_or_else(|| {
                if ha_tot > 0.001 {
                    "Proyectado (Ajuste)".to_string()
                } else {
                    "Sin Actividad".to_string()
                }
            });

        if ha_tot > 0.001 {
            valvs_prog += 1;
            ha_programada_tot += ha_tot;
            for d in 0..6 {
                dia_totales_ha[d] += ha_d[d];
                dia_totales_kg[d] += kg_d[d];
            }
        }
        kg_sap_tot += kg_tot;

        ruta_valvs.push(RutaValvulaDto {
            codigo_norm: cn.clone(),
            codigo: meta.codigo.clone(),
            sector: meta.sector.clone(),
            modulo: meta.modulo.clone(),
            turno: meta.turno.clone(),
            variedad: meta.variedad.clone(),
            area_ha: (meta.area * 100.0).round() / 100.0,
            ha_dias: ha_d.map(|x| (x * 100.0).round() / 100.0),
            kg_dias: kg_d.map(|x| (x * 10.0).round() / 10.0),
            ha_total: (ha_tot * 100.0).round() / 100.0,
            kg_total: (kg_tot * 10.0).round() / 10.0,
            kg_sap_total: (sap_tot * 10.0).round() / 10.0,
            dias_activos: format_dias_str(&ha_d, " ha"),
            estado: estado.clone(),
            cells_str,
        });

        if let Some(c) = c_opt {
            if c.tiene_campo || c.tiene_sap {
                match c.estado.as_str() {
                    "Conciliado OK" => kpis_c.conciliado_ok += 1,
                    "Desfase Reasignado" => {
                        kpis_c.conciliado_ok += 1;
                        kpis_c.desfase_dia += 1;
                    }
                    "Ruta sin Kilos SAP" => {
                        kpis_c.ruta_sin_sap += 1;
                        kpis_c.ha_sin_sap += c.ha_rc.iter().sum::<f64>();
                    }
                    "Kilos SAP sin Ruta" => {
                        kpis_c.sap_sin_ruta += 1;
                        kpis_c.kg_sin_ruta += c.kg_sin_ruta;
                    }
                    "Desfase de Día" => kpis_c.desfase_dia += 1,
                    "Cosecha Hoy (D+1)" => {
                        kpis_c.en_proceso_d1 += 1;
                        kpis_c.ha_en_proceso += c.ha_rc.iter().sum::<f64>();
                    }
                    _ => {}
                }
                concil_rows.push(ConciliacionRow {
                    codigo_norm: cn.clone(),
                    sector: meta.sector.clone(),
                    modulo: meta.modulo.clone(),
                    turno: meta.turno.clone(),
                    variedad: meta.variedad.clone(),
                    area_ha: (meta.area * 100.0).round() / 100.0,
                    ha_total_rc: (c.ha_rc.iter().sum::<f64>() * 100.0).round() / 100.0,
                    kg_total_sap: (sap_tot * 10.0).round() / 10.0,
                    detalle_campo: format_dias_str(&c.ha_rc, " ha"),
                    detalle_sap: format_dias_str(&sap_d, " kg"),
                    estado: c.estado.clone(),
                });
            }
        }
    }

    ruta_valvs.sort_by(|a, b| a.codigo_norm.cmp(&b.codigo_norm));
    concil_rows.sort_by(|a, b| {
        a.estado
            .cmp(&b.estado)
            .then_with(|| a.codigo_norm.cmp(&b.codigo_norm))
    });

    kpis_c.total = concil_rows.len();
    kpis_c.ha_sin_sap = (kpis_c.ha_sin_sap * 100.0).round() / 100.0;
    kpis_c.kg_sin_ruta = (kpis_c.kg_sin_ruta * 10.0).round() / 10.0;
    kpis_c.ha_en_proceso = (kpis_c.ha_en_proceso * 100.0).round() / 100.0;

    for d in 0..6 {
        dia_totales_ha[d] = (dia_totales_ha[d] * 10.0).round() / 10.0;
        dia_totales_kg[d] = (dia_totales_kg[d] * 10.0).round() / 10.0;
    }

    let homologados = bundle
        .homologados
        .iter()
        .filter(|h| h.campana == *camp && h.semana == sem)
        .cloned()
        .collect();

    let ruta_resp = RutaViewResponse {
        total_valvulas: ruta_valvs.len(),
        valvulas_programadas: valvs_prog,
        ha_programada: (ha_programada_tot * 100.0).round() / 100.0,
        kg_sap_total: (kg_sap_tot * 10.0).round() / 10.0,
        dia_totales_ha,
        dia_totales_kg,
        valvulas: ruta_valvs,
    };

    let concil_resp = ConciliacionViewResponse {
        kpis: kpis_c,
        rows: concil_rows,
        homologados,
    };

    (ruta_resp, concil_resp)
}
