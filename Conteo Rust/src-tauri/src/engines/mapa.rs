use serde::Serialize;
use std::collections::{BTreeSet, HashMap, HashSet};

use crate::engines::auditoria_f2::calcular_total_organos_acp;
use crate::engines::validacion_f1::calcular_validacion_f1;
use crate::models::{ConteoBdRow, DniInfo, MasterFilters, ProgramacionRow, ValvulaCatalogo};
use crate::norm::{homologar_codigo_mapa_acp, map_dia_a_num, normalizar_variedad_clave, num_a_dia_es};

#[derive(Debug, Clone, Serialize, Default)]
pub struct ValvulaMetricasCalor {
    pub botones_florales: f64,
    pub flores: f64,
    pub total_floral: f64,
    pub bayas_pequenas: f64,
    pub bayas_grandes_verdes: f64,
    pub fase_1: f64,
    pub fase_2: f64,
    pub bayas_cremas: f64,
    pub bayas_maduras: f64,
    pub bayas_cosechables: f64,
    pub yemas_hinchadas: f64,
    pub plantas_eval: f64,
    pub n_puntos: f64,
    pub total_organos: f64,
}

#[derive(Debug, Clone, Serialize)]
pub struct ValvulaMapaEstado {
    pub codigo_norm: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub dia_programado: String,
    pub evaluador: String,
    pub trabajador_prog: String,
    pub labores: String,
    pub pts_programados: i32,
    pub pts_ejecutados: i32,
    pub plantas_eval: f64,
    pub total_organos: f64,
    pub estado: String, // "ok" | "fuera_fecha" | "incompleto" | "faltante" | "no_prog" | "sin_actividad"
    pub metricas: ValvulaMetricasCalor,
}

#[derive(Debug, Clone, Serialize)]
pub struct ResumenEvalMapaRow {
    pub evaluacion: String,
    pub valv_prog: usize,
    pub valv_eval: usize,
    pub cumplimiento_pct: f64,
    pub jornales: usize,
    pub plantas: f64,
    pub plantas_por_valvula: f64,
    pub plantas_por_jornal: f64,
}

#[derive(Debug, Clone, Serialize)]
pub struct ResumenDiaMapaRow {
    pub dia: String,
    pub jornales: usize,
    pub valv_prog: usize,
    pub valv_eval: usize,
    pub cumplimiento_pct: f64,
    pub plantas: f64,
    pub plantas_por_valvula: f64,
    pub plantas_por_jornal: f64,
    pub frec_acum_valv: usize,
    pub frec_acum_pct: f64,
}

#[derive(Debug, Clone, Serialize, Default)]
pub struct MapaKpis {
    pub cumplimiento_pct: f64,
    pub valv_prog_total: usize,
    pub valv_eval_total: usize,
    pub jornales_total: usize,
    pub jornales_flores: usize,
    pub jornales_fases: usize,
    pub jornales_por_dia: f64,
    pub plantas_total: f64,
    pub plantas_por_valvula: f64,
    pub plantas_por_jornal: f64,
    pub frec_acum_max_pct: f64,
    pub n_ok: usize,
    pub n_fuera_fecha: usize,
    pub n_incompleto: usize,
    pub n_faltante: usize,
    pub n_no_prog: usize,
    pub n_unmapped: usize,
}

#[derive(Debug, Clone, Serialize)]
pub struct MapaPayload {
    pub valvulas: Vec<ValvulaMapaEstado>,
    pub resumen_eval: Vec<ResumenEvalMapaRow>,
    pub resumen_dia: Vec<ResumenDiaMapaRow>,
    pub kpis: MapaKpis,
}

fn r1(v: f64) -> f64 {
    (v * 10.0).round() / 10.0
}
fn r2(v: f64) -> f64 {
    (v * 100.0).round() / 100.0
}

fn contar_jornales(rows: &[&ConteoBdRow]) -> usize {
    let mut set: HashSet<(String, String)> = HashSet::new();
    for r in rows {
        let pers = r
            .dni
            .as_deref()
            .filter(|s| !s.trim().is_empty())
            .or(r.nombres.as_deref())
            .unwrap_or("")
            .trim()
            .to_string();
        let day_key = r
            .fecha
            .as_deref()
            .filter(|s| !s.trim().is_empty())
            .or(r.dia.as_deref())
            .unwrap_or("")
            .trim()
            .to_string();
        if !pers.is_empty() && !day_key.is_empty() {
            set.insert((pers, day_key));
        }
    }
    set.len()
}

pub fn calcular_mapa_payload(
    datos_in: &[ConteoBdRow],
    prog_in: &[ProgramacionRow],
    _catalogo: &[ValvulaCatalogo],
    filters: &MasterFilters,
    kmz_valvulas: &HashMap<String, HashSet<String>>,
    master_dni: &HashMap<String, DniInfo>,
    mapa_labor: Option<&str>,
) -> MapaPayload {
    type Key3 = (String, i32, i32);

    // Filtro de labor propio del toolbar del Mapa ("ambas" | "Conteo de Flores" | "Conteo de Fases")
    let lab_sel = mapa_labor.unwrap_or("ambas");
    let filter_lab_bd = |r: &ConteoBdRow| -> bool {
        match lab_sel {
            "Conteo de Flores" => r.es_flores(),
            "Conteo de Fases" => !r.es_flores(),
            _ => true,
        }
    };
    let filter_lab_prog = |p: &ProgramacionRow| -> bool {
        let l = p.labor.as_deref().unwrap_or("").to_lowercase();
        if !(l.contains("conteo de flores") || l.contains("conteo de fases")) {
            return false;
        }
        match lab_sel {
            "Conteo de Flores" => l.contains("flor"),
            "Conteo de Fases" => l.contains("fase"),
            _ => true,
        }
    };

    let datos: Vec<ConteoBdRow> = datos_in.iter().filter(|r| filter_lab_bd(r)).cloned().collect();
    let prog: Vec<ProgramacionRow> = prog_in.iter().filter(|p| filter_lab_prog(p)).cloned().collect();

    // Reutilizar Fase 1 para clasificar exactamente: fuera_fecha, faltante (0%) e incompleto/sobrante
    let f1 = calcular_validacion_f1(&datos, &prog, prog_in, filters, kmz_valvulas, master_dni);
    let ids_ff: HashSet<Key3> = f1
        .fuera_fecha
        .iter()
        .map(|r| (r.modulo.clone(), r.turno, r.valvula))
        .collect();
    let ids_falt_0: HashSet<Key3> = f1
        .faltante
        .iter()
        .filter(|r| r.pts_ejecutados == 0)
        .map(|r| (r.modulo.clone(), r.turno, r.valvula))
        .collect();
    let mut ids_incomp: HashSet<Key3> = f1
        .faltante
        .iter()
        .filter(|r| r.pts_ejecutados > 0)
        .map(|r| (r.modulo.clone(), r.turno, r.valvula))
        .collect();
    for s in &f1.sobrante {
        ids_incomp.insert((s.modulo.clone(), s.turno, s.valvula));
    }

    // 1. Indexar programación por válvula (soporta doble variedad)
    struct ProgAcc {
        pts: i32,
        variedades: BTreeSet<String>,
        dia: String,
        trabajadores: HashSet<String>,
        labores: HashSet<String>,
    }
    let mut prog_map: HashMap<Key3, ProgAcc> = HashMap::new();
    for p in &prog {
        let k = (
            p.modulo.clone().unwrap_or_default(),
            p.turno.unwrap_or(0),
            p.valvula.unwrap_or(0),
        );
        let e = prog_map.entry(k).or_insert_with(|| ProgAcc {
            pts: 0,
            variedades: BTreeSet::new(),
            dia: p.dia_programado.clone().unwrap_or_default(),
            trabajadores: HashSet::new(),
            labores: HashSet::new(),
        });
        let pts_def = if p.muestras_programadas.is_none()
            && p.muestra_programada
                .as_deref()
                .map(|s| {
                    let l = s.trim().to_lowercase();
                    l.is_empty() || l == "sin definir" || l == "2 pts"
                })
                .unwrap_or(false)
        {
            0
        } else {
            p.puntos_programados.unwrap_or(0).max(0)
        };
        e.pts += pts_def;
        if let Some(ref vr) = p.variedad {
            let vc = vr.trim().to_uppercase();
            if !vc.is_empty() {
                e.variedades.insert(vc);
            }
        }
        if let Some(ref t) = p.trabajador {
            if !t.trim().is_empty() {
                e.trabajadores.insert(t.trim().to_string());
            }
        }
        if let Some(ref l) = p.labor {
            if !l.trim().is_empty() {
                e.labores.insert(l.trim().to_string());
            }
        }
    }

    // 2. Indexar ejecución por válvula (distinct_pts incluye variedad para válvulas de doble variedad)
    struct ExecAcc {
        distinct_pts: HashSet<(String, String, i32)>,
        n_rows: usize,
        tot_org: f64,
        variedades: BTreeSet<String>,
        dia: String,
        evaluadores: HashSet<String>,
        labores: HashSet<String>,
        sum_bot: f64,
        sum_flo: f64,
        sum_bp: f64,
        sum_bg: f64,
        sum_f1: f64,
        sum_f2: f64,
        sum_cr: f64,
        sum_ma: f64,
        sum_co: f64,
        sum_ye: f64,
        sum_mu: f64,
    }
    let mut exec_map: HashMap<Key3, ExecAcc> = HashMap::new();
    for r in &datos {
        let k = (r.modulo_norm(), r.turno.unwrap_or(0), r.valvula.unwrap_or(0));
        let e = exec_map.entry(k).or_insert_with(|| ExecAcc {
            distinct_pts: HashSet::new(),
            n_rows: 0,
            tot_org: 0.0,
            variedades: BTreeSet::new(),
            dia: r
                .dia
                .as_deref()
                .and_then(map_dia_a_num)
                .map(|n| num_a_dia_es(n as u32).to_string())
                .unwrap_or_default(),
            evaluadores: HashSet::new(),
            labores: HashSet::new(),
            sum_bot: 0.0,
            sum_flo: 0.0,
            sum_bp: 0.0,
            sum_bg: 0.0,
            sum_f1: 0.0,
            sum_f2: 0.0,
            sum_cr: 0.0,
            sum_ma: 0.0,
            sum_co: 0.0,
            sum_ye: 0.0,
            sum_mu: 0.0,
        });
        let var_norm = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
        e.distinct_pts.insert((r.labor_norm().to_string(), var_norm, r.punto.unwrap_or(1)));
        if let Some(ref vr) = r.variedad {
            let vc = vr.trim().to_uppercase();
            if !vc.is_empty() {
                e.variedades.insert(vc);
            }
        }
        e.n_rows += 1;
        e.tot_org += calcular_total_organos_acp(r, r.es_flores());
        if let Some(ref nm) = r.nombres {
            if !nm.trim().is_empty() {
                e.evaluadores.insert(nm.trim().to_string());
            }
        }
        e.labores.insert(r.labor_norm().to_string());
        e.sum_bot += r.botones_florales.unwrap_or(0.0);
        e.sum_flo += r.flores.unwrap_or(0.0);
        e.sum_bp += r.bayas_pequenas.unwrap_or(0.0);
        e.sum_bg += r.bayas_grandes_verdes.unwrap_or(0.0);
        e.sum_f1 += r.fase_1.unwrap_or(0.0);
        e.sum_f2 += r.fase_2.unwrap_or(0.0);
        e.sum_cr += r.bayas_cremas.unwrap_or(0.0);
        e.sum_ma += r.bayas_maduras.unwrap_or(0.0);
        e.sum_co += r.bayas_cosechables.unwrap_or(0.0);
        e.sum_ye += r.yemas_hinchadas.unwrap_or(0.0);
        e.sum_mu += r.muestra.unwrap_or(0.0).max(0.0);
    }

    // 3. Construir vector de válvulas con los 6 estados oficiales de Conteo R
    let all_keys: HashSet<Key3> = prog_map.keys().chain(exec_map.keys()).cloned().collect();
    let mut valvulas = Vec::with_capacity(all_keys.len());
    let mut n_ok = 0usize;
    let mut n_ff = 0usize;
    let mut n_incomp = 0usize;
    let mut n_falt = 0usize;
    let mut n_noprog = 0usize;
    let mut n_unmapped = 0usize;

    for k in all_keys {
        let p_info = prog_map.get(&k);
        let e_info = exec_map.get(&k);
        let esta_prog = p_info.is_some();
        let pts_p = p_info.map(|x| x.pts).unwrap_or(0);
        let pts_e = e_info.map(|x| x.distinct_pts.len() as i32).unwrap_or(0);

        let estado = if ids_falt_0.contains(&k) && pts_e == 0 {
            n_falt += 1;
            "faltante"
        } else if ids_incomp.contains(&k) {
            n_incomp += 1;
            "incompleto"
        } else if ids_ff.contains(&k) {
            n_ff += 1;
            "fuera_fecha"
        } else if pts_e > 0 && !esta_prog {
            n_noprog += 1;
            "no_prog"
        } else if pts_e > 0 && esta_prog {
            n_ok += 1;
            "ok"
        } else if esta_prog && pts_e == 0 {
            "sin_actividad"
        } else {
            "sin_actividad"
        };

        let code_hom = homologar_codigo_mapa_acp(&format!("M{}-T{}-V{}", k.0, k.1, k.2));
        if pts_e > 0 && !kmz_valvulas.is_empty() && !kmz_valvulas.contains_key(&code_hom) {
            n_unmapped += 1;
        }

        let mut all_vars: BTreeSet<String> = BTreeSet::new();
        if let Some(p) = p_info {
            for v in &p.variedades { all_vars.insert(v.clone()); }
        }
        if let Some(ex) = e_info {
            for v in &ex.variedades { all_vars.insert(v.clone()); }
        }
        let variedad = all_vars.into_iter().collect::<Vec<_>>().join(" / ");
        let dia_prog = p_info
            .map(|x| x.dia.clone())
            .filter(|s| !s.is_empty())
            .or_else(|| e_info.map(|x| x.dia.clone()))
            .unwrap_or_default();

        let eval_str = e_info
            .map(|x| {
                let mut v: Vec<String> = x.evaluadores.iter().cloned().collect();
                v.sort();
                v.join(", ")
            })
            .unwrap_or_default();
        let prog_str = p_info
            .map(|x| {
                let mut v: Vec<String> = x.trabajadores.iter().cloned().collect();
                v.sort();
                v.into_iter().take(2).collect::<Vec<_>>().join(", ")
            })
            .unwrap_or_default();
        let lab_str = e_info
            .map(|x| {
                let mut v: Vec<String> = x.labores.iter().cloned().collect();
                v.sort();
                v.join(" + ")
            })
            .filter(|s| !s.is_empty())
            .or_else(|| {
                p_info.map(|x| {
                    let mut v: Vec<String> = x.labores.iter().cloned().collect();
                    v.sort();
                    v.join(" + ")
                })
            })
            .unwrap_or_default();

        let (plantas_eval, metricas) = if let Some(ex) = e_info {
            let m = ex.sum_mu.max(1.0);
            let p_bot = r2(ex.sum_bot / m);
            let p_flo = r2(ex.sum_flo / m);
            let p_bp = r2(ex.sum_bp / m);
            let p_bg = r2(ex.sum_bg / m);
            let p_f1 = r2(ex.sum_f1 / m);
            let p_f2 = r2(ex.sum_f2 / m);
            let p_cr = r2(ex.sum_cr / m);
            let p_ma = r2(ex.sum_ma / m);
            let p_co = r2(ex.sum_co / m);
            let p_ye = r2(ex.sum_ye / m);
            let tot_org_pl = r2(p_bot + p_flo + p_bp + p_bg + p_f1 + p_f2 + p_cr + p_ma);
            (
                ex.sum_mu.round(),
                ValvulaMetricasCalor {
                    botones_florales: p_bot,
                    flores: p_flo,
                    total_floral: r2(p_bot + p_flo),
                    bayas_pequenas: p_bp,
                    bayas_grandes_verdes: p_bg,
                    fase_1: p_f1,
                    fase_2: p_f2,
                    bayas_cremas: p_cr,
                    bayas_maduras: p_ma,
                    bayas_cosechables: p_co,
                    yemas_hinchadas: p_ye,
                    plantas_eval: ex.sum_mu.round(),
                    n_puntos: ex.n_rows as f64,
                    total_organos: tot_org_pl,
                },
            )
        } else {
            (0.0, ValvulaMetricasCalor::default())
        };

        valvulas.push(ValvulaMapaEstado {
            codigo_norm: code_hom,
            modulo: k.0,
            turno: k.1,
            valvula: k.2,
            variedad,
            dia_programado: dia_prog,
            evaluador: eval_str,
            trabajador_prog: prog_str,
            labores: lab_str,
            pts_programados: pts_p,
            pts_ejecutados: pts_e,
            plantas_eval,
            total_organos: e_info.map(|x| x.tot_org.round()).unwrap_or(0.0),
            estado: estado.to_string(),
            metricas,
        });
    }

    // 4. Indicadores por Evaluación (Conteo de Flores, Conteo de Fases, Total Consolidado)
    let lab_list: Vec<&str> = match lab_sel {
        "Conteo de Flores" => vec!["Conteo de Flores"],
        "Conteo de Fases" => vec!["Conteo de Fases"],
        _ => vec!["Conteo de Flores", "Conteo de Fases"],
    };
    let mut resumen_eval = Vec::new();
    let mut jorn_flores = 0usize;
    let mut jorn_fases = 0usize;

    for lb in &lab_list {
        let es_fl = *lb == "Conteo de Flores";
        let sub_c: Vec<&ConteoBdRow> = datos.iter().filter(|r| r.es_flores() == es_fl).collect();
        let sub_p: Vec<&ProgramacionRow> = prog
            .iter()
            .filter(|p| {
                let l = p.labor.as_deref().unwrap_or("").to_lowercase();
                if es_fl { l.contains("flor") } else { l.contains("fase") }
            })
            .collect();
        let vp_set: HashSet<Key3> = sub_p
            .iter()
            .map(|p| (p.modulo.clone().unwrap_or_default(), p.turno.unwrap_or(0), p.valvula.unwrap_or(0)))
            .collect();
        let ve_set: HashSet<Key3> = sub_c
            .iter()
            .map(|r| (r.modulo_norm(), r.turno.unwrap_or(0), r.valvula.unwrap_or(0)))
            .collect();
        let vp = vp_set.len();
        let ve = ve_set.len();
        let ve_prog = if vp > 0 { ve_set.intersection(&vp_set).count() } else { ve };
        let cump = if vp > 0 { r1(100.0 * ve_prog as f64 / vp as f64) } else if ve > 0 { 100.0 } else { 0.0 };
        let jorn = contar_jornales(&sub_c);
        if es_fl { jorn_flores = jorn; } else { jorn_fases = jorn; }
        let plan: f64 = sub_c.iter().map(|r| r.muestra.unwrap_or(0.0)).sum();
        resumen_eval.push(ResumenEvalMapaRow {
            evaluacion: (*lb).to_string(),
            valv_prog: vp,
            valv_eval: ve,
            cumplimiento_pct: cump,
            jornales: jorn,
            plantas: plan.round(),
            plantas_por_valvula: if ve > 0 { r1(plan / ve as f64) } else { 0.0 },
            plantas_por_jornal: if jorn > 0 { r1(plan / jorn as f64) } else { 0.0 },
        });
    }

    let vp_tot_set: HashSet<Key3> = prog
        .iter()
        .map(|p| (p.modulo.clone().unwrap_or_default(), p.turno.unwrap_or(0), p.valvula.unwrap_or(0)))
        .collect();
    let ve_tot_set: HashSet<Key3> = datos
        .iter()
        .map(|r| (r.modulo_norm(), r.turno.unwrap_or(0), r.valvula.unwrap_or(0)))
        .collect();
    let vp_tot = vp_tot_set.len();
    let ve_tot = ve_tot_set.len();
    let ve_tot_prog = if vp_tot > 0 { ve_tot_set.intersection(&vp_tot_set).count() } else { ve_tot };
    let cump_tot = if vp_tot > 0 {
        r1(100.0 * ve_tot_prog as f64 / vp_tot as f64)
    } else if ve_tot > 0 {
        100.0
    } else {
        0.0
    };
    let all_c_refs: Vec<&ConteoBdRow> = datos.iter().collect();
    let jorn_tot = contar_jornales(&all_c_refs);
    let plan_tot: f64 = datos.iter().map(|r| r.muestra.unwrap_or(0.0)).sum();

    if lab_list.len() > 1 {
        resumen_eval.push(ResumenEvalMapaRow {
            evaluacion: "Total Consolidado".to_string(),
            valv_prog: vp_tot,
            valv_eval: ve_tot,
            cumplimiento_pct: cump_tot,
            jornales: jorn_tot,
            plantas: plan_tot.round(),
            plantas_por_valvula: if ve_tot > 0 { r1(plan_tot / ve_tot as f64) } else { 0.0 },
            plantas_por_jornal: if jorn_tot > 0 { r1(plan_tot / jorn_tot as f64) } else { 0.0 },
        });
    }

    // 5. Avance Diario · Jornales y Frecuencia Acumulada (Lunes..Domingo)
    let orden_dias = ["Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo"];
    let mut resumen_dia = Vec::new();
    let denom_frec = if vp_tot > 0 { vp_tot } else { ve_tot.max(1) };
    let mut acum_valvs: HashSet<Key3> = HashSet::new();

    for (idx, dia_lbl) in orden_dias.iter().enumerate() {
        let d_num = (idx + 1) as i32;
        let sc: Vec<&ConteoBdRow> = datos
            .iter()
            .filter(|r| r.dia.as_deref().and_then(map_dia_a_num) == Some(d_num))
            .collect();
        let sp: Vec<&ProgramacionRow> = prog
            .iter()
            .filter(|p| p.dia_programado.as_deref().and_then(map_dia_a_num) == Some(d_num))
            .collect();
        if sc.is_empty() && sp.is_empty() {
            continue;
        }
        let vp_d_set: HashSet<Key3> = sp
            .iter()
            .map(|p| (p.modulo.clone().unwrap_or_default(), p.turno.unwrap_or(0), p.valvula.unwrap_or(0)))
            .collect();
        let ve_d_set: HashSet<Key3> = sc
            .iter()
            .map(|r| (r.modulo_norm(), r.turno.unwrap_or(0), r.valvula.unwrap_or(0)))
            .collect();
        for k in &ve_d_set {
            acum_valvs.insert(k.clone());
        }
        let vp_d = vp_d_set.len();
        let ve_d = ve_d_set.len();
        let ve_d_prog = if vp_d > 0 { ve_d_set.intersection(&vp_d_set).count() } else { ve_d };
        let cump_d = if vp_d > 0 { r1(100.0 * ve_d_prog as f64 / vp_d as f64) } else if ve_d > 0 { 100.0 } else { 0.0 };
        let j_d = contar_jornales(&sc);
        let pl_d: f64 = sc.iter().map(|r| r.muestra.unwrap_or(0.0)).sum();
        let frec_v = acum_valvs.len();
        let frec_pct = r1((100.0 * frec_v as f64 / denom_frec as f64).min(100.0));

        resumen_dia.push(ResumenDiaMapaRow {
            dia: (*dia_lbl).to_string(),
            jornales: j_d,
            valv_prog: vp_d,
            valv_eval: ve_d,
            cumplimiento_pct: cump_d,
            plantas: pl_d.round(),
            plantas_por_valvula: if ve_d > 0 { r1(pl_d / ve_d as f64) } else { 0.0 },
            plantas_por_jornal: if j_d > 0 { r1(pl_d / j_d as f64) } else { 0.0 },
            frec_acum_valv: frec_v,
            frec_acum_pct: frec_pct,
        });
    }

    let dias_con_jorn = resumen_dia.iter().filter(|d| d.jornales > 0).count().max(1);
    let frec_max = resumen_dia.last().map(|d| d.frec_acum_pct).unwrap_or(0.0);

    let kpis = MapaKpis {
        cumplimiento_pct: cump_tot,
        valv_prog_total: vp_tot,
        valv_eval_total: ve_tot,
        jornales_total: jorn_tot,
        jornales_flores: jorn_flores,
        jornales_fases: jorn_fases,
        jornales_por_dia: r1(jorn_tot as f64 / dias_con_jorn as f64),
        plantas_total: plan_tot.round(),
        plantas_por_valvula: if ve_tot > 0 { r1(plan_tot / ve_tot as f64) } else { 0.0 },
        plantas_por_jornal: if jorn_tot > 0 { r1(plan_tot / jorn_tot as f64) } else { 0.0 },
        frec_acum_max_pct: frec_max,
        n_ok,
        n_fuera_fecha: n_ff,
        n_incompleto: n_incomp,
        n_faltante: n_falt,
        n_no_prog: n_noprog,
        n_unmapped,
    };

    MapaPayload {
        valvulas,
        resumen_eval,
        resumen_dia,
        kpis,
    }
}
