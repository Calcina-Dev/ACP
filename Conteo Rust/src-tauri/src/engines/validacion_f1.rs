use chrono::{Datelike, NaiveTime};
use serde::Serialize;
use std::collections::{HashMap, HashSet};

use crate::models::{ConteoBdRow, DniInfo, KpiCard, MasterFilters, ProgramacionRow};
use crate::norm::{
    extraer_solo_fecha, homologar_codigo_mapa_acp, map_dia_a_num, normalizar_variedad_clave,
    now_lima, obtener_semana_en_curso_lima, parsear_fecha_hora_subida,
};

#[derive(Debug, Clone, Serialize)]
pub struct FaltanteRow {
    pub semana: String,
    pub dia_programado: String,
    pub fecha_programada: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub labor: String,
    pub dni_programado: String,
    pub evaluador_programado: String,
    pub lider_modulo: String,
    pub pts_programados: i32,
    pub pts_ejecutados: i32,
    pub pts_faltantes: i32,
    pub estado: String,
    pub primer_envio: String,
    pub ultimo_envio: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct SobranteRow {
    pub semana: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub labor: String,
    pub pts_programados: i32,
    pub pts_ejecutados: i32,
    pub excedente: i32,
    pub evaluadores: String,
    pub lider_modulo: String,
    pub fechas: String,
    pub dia: String,
    pub primer_envio: String,
    pub ultimo_envio: String,
    pub row_ids: Vec<usize>,
}

#[derive(Debug, Clone, Serialize)]
pub struct FueraFechaRow {
    pub row_id: usize,
    pub semana: String,
    pub fecha_eval: String,
    pub dia_eval: String,
    pub fecha_subida: String,
    pub fecha_programada: String,
    pub dia_programado: String,
    pub equipo: String,
    pub lider_modulo: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub punto: i32,
    pub variedad: String,
    pub labor: String,
    pub dni: String,
    pub nombres: String,
    pub motivo: String,
    pub retraso_horas: f64,
    pub retraso_txt: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct ValvSinProgRow {
    pub row_id: usize,
    pub semana: String,
    pub fecha: String,
    pub dia: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub punto: i32,
    pub variedad: String,
    pub labor: String,
    pub dni: String,
    pub nombres: String,
    pub lider_modulo: String,
    pub tipo_incidencia: String,
    pub detalle: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct EvalNoAsignadoRow {
    pub row_id: usize,
    pub categoria_error: String,
    pub lider_modulo: String,
    pub semana: String,
    pub fecha: String,
    pub dia: String,
    pub dia_programado: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub punto: i32,
    pub variedad: String,
    pub labor: String,
    pub dni_ejecutor: String,
    pub nombre_ejecutor: String,
    pub dni_programado: String,
    pub nombre_programado: String,
    pub motivo_error: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct ResumenF1Row {
    pub dni: String,
    pub evaluador: String,
    pub lider_modulo: String,
    pub modulos: String,
    pub faltantes: usize,
    pub sobrantes: usize,
    pub sin_programacion: usize,
    pub fuera_fecha: usize,
    pub valv_sin_prog: usize,
    pub eval_no_asignado: usize,
    pub total_incidencias: usize,
}

#[derive(Debug, Clone, Serialize)]
pub struct ValidacionF1Payload {
    pub kpis: Vec<KpiCard>,
    pub faltante: Vec<FaltanteRow>,
    pub sobrante: Vec<SobranteRow>,
    pub fuera_fecha: Vec<FueraFechaRow>,
    pub valv_futuro: Vec<ValvSinProgRow>,
    pub eval_no_asignado: Vec<EvalNoAsignadoRow>,
    pub resumen_f1: Vec<ResumenF1Row>,
    pub n_programado_corte: usize,
    pub n_ejecutado_valvulas: usize,
    pub pct_avance: f64,
    pub n_bloqueantes: usize,
}

fn hora_corte_para_dni(dni: &str, master_dni: &HashMap<String, DniInfo>) -> NaiveTime {
    let tiene_equipo = master_dni
        .get(dni.trim())
        .map(|info| info.tiene_equipo)
        .unwrap_or(false);
    if tiene_equipo {
        NaiveTime::from_hms_opt(17, 30, 0).unwrap()
    } else {
        NaiveTime::from_hms_opt(18, 30, 0).unwrap()
    }
}

/// Filtra programación de la semana evaluada aplicando regla de corte ACP (17:30 Con Equipo / 18:30 Sin Equipo).
pub fn filtrar_prog_con_corte(
    prog: &[ProgramacionRow],
    sem_eval: Option<i32>,
    master_dni: &HashMap<String, DniInfo>,
) -> Vec<ProgramacionRow> {
    let sem_actual = obtener_semana_en_curso_lima();
    let sem_e = sem_eval.unwrap_or(sem_actual);
    let ahora = now_lima();
    let wd = (ahora.date().weekday().num_days_from_monday() + 1) as i32;

    // Solo labores evaluables en Conteo (Conteo de Flores y Conteo de Fases)
    let eval_only: Vec<ProgramacionRow> = prog
        .iter()
        .filter(|p| {
            let l = p.labor.as_deref().unwrap_or("").to_lowercase();
            l.contains("conteo de flores") || l.contains("conteo de fases")
        })
        .cloned()
        .collect();

    if sem_e < sem_actual {
        return eval_only;
    }
    if sem_e > sem_actual {
        return Vec::new();
    }

    eval_only
        .into_iter()
        .filter(|p| {
            let d = p
                .dia_programado
                .as_deref()
                .and_then(map_dia_a_num)
                .unwrap_or(5);
            if wd >= 6 {
                return d <= 5;
            }
            if d < wd {
                return true;
            }
            if d > wd {
                return false;
            }
            let dni = p.dni_o_codigo.as_deref().unwrap_or("");
            ahora.time() >= hora_corte_para_dni(dni, master_dni)
        })
        .collect()
}

fn es_lider_valido(s: &str) -> bool {
    let t = s.trim();
    if t.is_empty() {
        return false;
    }
    let low = t.to_lowercase();
    !matches!(
        low.as_str(),
        "no asignado"
            | "no especificado"
            | "sin líder"
            | "sin lider"
            | "sin líder de turno"
            | "sin lider de turno"
            | "sin asignar"
            | "-"
            | "—"
    )
}

fn modulo_base(m: &str) -> &str {
    m.split('.').next().unwrap_or(m).trim()
}

/// Construye mapa de Líder de Turno SOLO desde la programación de la semana evaluada (`sem_eval`).
/// No hace fallback a semanas anteriores ni al encabezado estático ni a la hoja DNI: si un módulo/día
/// no tiene `LIDER DE TURNO` en la semana evaluada, debe quedar como `"Sin líder de turno"`.
fn build_lider_by_mod(
    prog_context: &[ProgramacionRow],
    sem_eval: i32,
) -> HashMap<String, String> {
    let mut out: HashMap<String, String> = HashMap::new();
    let mut base: HashMap<String, String> = HashMap::new();

    for p in prog_context {
        if p.semana_num != Some(sem_eval) {
            continue;
        }
        let Some(ref m_raw) = p.modulo else { continue };
        let m = m_raw.trim();
        if m.is_empty() {
            continue;
        }
        let Some(ref lid_raw) = p.lider_modulo else { continue };
        let lid = lid_raw.trim();
        if !es_lider_valido(lid) {
            continue;
        }
        out.entry(m.to_string()).or_insert_with(|| lid.to_string());
        let mb = modulo_base(m);
        if mb != m && !mb.is_empty() {
            base.entry(mb.to_string()).or_insert_with(|| lid.to_string());
        }
    }

    for (k, v) in base {
        out.entry(k).or_insert(v);
    }
    out
}

fn resolver_lider(
    opt_lid: Option<&str>,
    modulo: &str,
    lider_by_mod: &HashMap<String, String>,
) -> String {
    if let Some(s) = opt_lid {
        if es_lider_valido(s) {
            return s.trim().to_string();
        }
        // Si la programación explícitamente dijo "Sin líder de turno", respetarlo (NO sustituir con otro día)
        let low = s.trim().to_lowercase();
        if low == "sin líder de turno" || low == "sin lider de turno" {
            return "Sin líder de turno".to_string();
        }
    }
    let m = modulo.trim();
    if let Some(l) = lider_by_mod.get(m) {
        return l.clone();
    }
    let mb = modulo_base(m);
    if let Some(l) = lider_by_mod.get(mb) {
        return l.clone();
    }
    "Sin líder de turno".to_string()
}

/// Ejecuta todas las validaciones de Fase 1 (Faltante + secuencia, Sobrante, Ubicación/Variedad/Reevaluado/Futuro, Fuera de Fecha 17:30/18:30, Eval. No Asignado y Resumen).
pub fn calcular_validacion_f1(
    datos: &[ConteoBdRow],
    prog_all: &[ProgramacionRow],
    prog_context: &[ProgramacionRow],
    filters: &MasterFilters,
    kmz_valvulas: &HashMap<String, HashSet<String>>,
    master_dni: &HashMap<String, DniInfo>,
) -> ValidacionF1Payload {
    calcular_validacion_f1_con_exec_global(
        datos,
        datos,
        prog_all,
        prog_context,
        filters,
        kmz_valvulas,
        master_dni,
    )
}

/// Variante que recibe `datos_exec_global` (sin filtro de evaluador) para verificar si las válvulas
/// programadas ya fueron ejecutadas en campo (aunque las haya cubierto otro evaluador), evitando falsos
/// "No ejecutada" al filtrar por un evaluador específico.
pub fn calcular_validacion_f1_con_exec_global(
    datos: &[ConteoBdRow],
    datos_exec_global: &[ConteoBdRow],
    prog_all: &[ProgramacionRow],
    prog_context: &[ProgramacionRow],
    filters: &MasterFilters,
    kmz_valvulas: &HashMap<String, HashSet<String>>,
    master_dni: &HashMap<String, DniInfo>,
) -> ValidacionF1Payload {
    let sem_actual = obtener_semana_en_curso_lima();
    let sem_eval = filters.semana.unwrap_or(sem_actual);
    let ahora = now_lima();
    let hoy = ahora.date();

    let prog_eval_all: Vec<ProgramacionRow> = prog_all
        .iter()
        .filter(|p| {
            let l = p.labor.as_deref().unwrap_or("").to_lowercase();
            l.contains("conteo de flores") || l.contains("conteo de fases")
        })
        .cloned()
        .collect();

    let prog_corte = filtrar_prog_con_corte(&prog_eval_all, Some(sem_eval), master_dni);

    // Indexar programación completa por clave de 5 campos (Modulo, Turno, Valvula, Variedad_Norm, Labor)
    // Paridad 1:1 con Conteo R (`programaciones_engine.R:4723`) para soportar válvulas con doble variedad.
    type Key5 = (String, i32, i32, String, String);
    let mut prog_by_key: HashMap<Key5, Vec<&ProgramacionRow>> = HashMap::new();
    let mut prog_vars_by_mtv: HashMap<(String, i32, i32), HashSet<String>> = HashMap::new();
    let lider_by_mod = build_lider_by_mod(
        if prog_context.is_empty() { prog_all } else { prog_context },
        sem_eval,
    );
    for p in &prog_eval_all {
        let m_s = p.modulo.clone().unwrap_or_default();
        let t_i = p.turno.unwrap_or(0);
        let v_i = p.valvula.unwrap_or(0);
        let var_k = normalizar_variedad_clave(p.variedad.as_deref().unwrap_or(""));
        let k = (m_s.clone(), t_i, v_i, var_k.clone(), p.labor.clone().unwrap_or_default());
        prog_by_key.entry(k).or_default().push(p);
        if !var_k.is_empty() {
            prog_vars_by_mtv.entry((m_s.clone(), t_i, v_i)).or_default().insert(var_k);
        }
    }

    // Indexar datos ejecutados por clave de 5 campos (Modulo, Turno, Valvula, Variedad_Norm, Labor)
    let mut exec_by_key: HashMap<Key5, Vec<&ConteoBdRow>> = HashMap::new();
    for r in datos {
        let k = (
            r.modulo_norm(),
            r.turno.unwrap_or(0),
            r.valvula.unwrap_or(0),
            normalizar_variedad_clave(r.variedad.as_deref().unwrap_or("")),
            r.labor_norm().to_string(),
        );
        exec_by_key.entry(k).or_default().push(r);
    }
    let mut exec_by_key_global: HashMap<Key5, Vec<&ConteoBdRow>> = HashMap::new();
    for r in datos_exec_global {
        let k = (
            r.modulo_norm(),
            r.turno.unwrap_or(0),
            r.valvula.unwrap_or(0),
            normalizar_variedad_clave(r.variedad.as_deref().unwrap_or("")),
            r.labor_norm().to_string(),
        );
        exec_by_key_global.entry(k).or_default().push(r);
    }

    // 1. FALTANTE (contra programación con corte horario, incluyendo Variedad)
    let mut faltante: Vec<FaltanteRow> = Vec::new();
    let mut prog_corte_keys: HashSet<Key5> = HashSet::new();
    let mut ejecutadas_corte = 0usize;

    // Helper: devuelve Some(pts) solo cuando M. flores / M. fases fue realmente definido en el Excel.
    // Si la celda estaba vacía (None, 0, "Sin definir" o el antiguo fallback "2 pts" sin muestras_programadas), devuelve None.
    let pts_prog_definidos = |p: &ProgramacionRow| -> Option<i32> {
        if p.muestras_programadas.is_none() {
            if let Some(ref txt) = p.muestra_programada {
                let low = txt.trim().to_lowercase();
                if low.is_empty() || low == "sin definir" || low == "2 pts" {
                    return None;
                }
            }
        }
        p.puntos_programados.filter(|&v| v > 0)
    };

    let rango_envio = |rows_opt: Option<&Vec<&ConteoBdRow>>| -> (String, String) {
        let Some(rows) = rows_opt else {
            return (String::new(), String::new());
        };
        let mut parsed: Vec<(chrono::NaiveDateTime, String)> = Vec::new();
        let mut raw_only: Vec<String> = Vec::new();
        for r in rows {
            let s = r.fecha_subida.as_deref().unwrap_or("").trim();
            if s.is_empty() {
                continue;
            }
            if let Some(dt) = parsear_fecha_hora_subida(s) {
                parsed.push((dt, s.to_string()));
            } else {
                raw_only.push(s.to_string());
            }
        }
        if !parsed.is_empty() {
            parsed.sort_by_key(|(dt, _)| *dt);
            let first = parsed.first().map(|(_, s)| s.clone()).unwrap_or_default();
            let last = parsed.last().map(|(_, s)| s.clone()).unwrap_or_default();
            return (first, last);
        }
        if !raw_only.is_empty() {
            raw_only.sort();
            let first = raw_only.first().cloned().unwrap_or_default();
            let last = raw_only.last().cloned().unwrap_or_default();
            return (first, last);
        }
        (String::new(), String::new())
    };

    for p in &prog_corte {
        let var_k = normalizar_variedad_clave(p.variedad.as_deref().unwrap_or(""));
        let k = (
            p.modulo.clone().unwrap_or_default(),
            p.turno.unwrap_or(0),
            p.valvula.unwrap_or(0),
            var_k,
            p.labor.clone().unwrap_or_default(),
        );
        if !prog_corte_keys.insert(k.clone()) {
            continue;
        }
        let pts_prog_opt = pts_prog_definidos(p);
        let uniq_ptos: HashSet<i32> = exec_by_key_global
            .get(&k)
            .map(|rows| rows.iter().filter_map(|r| r.punto).collect())
            .unwrap_or_default();
        let pts_exec = uniq_ptos.len() as i32;

        if let Some(pts_prog) = pts_prog_opt {
            let secuencia_ok = (1..=pts_prog).all(|expected| uniq_ptos.contains(&expected));
            if pts_exec >= pts_prog && secuencia_ok {
                ejecutadas_corte += 1;
            } else {
                let estado = if pts_exec == 0 {
                    "No ejecutada".to_string()
                } else if pts_exec >= pts_prog && !secuencia_ok {
                    "Secuencia incompleta".to_string()
                } else {
                    "Incompleta".to_string()
                };
                let (p_env, u_env) = rango_envio(exec_by_key_global.get(&k));
                faltante.push(FaltanteRow {
                    semana: p.semana.clone().unwrap_or_else(|| format!("Sem {}", sem_eval)),
                    dia_programado: p.dia_programado.clone().unwrap_or_default(),
                    fecha_programada: p.fecha_programada.clone().unwrap_or_default(),
                    modulo: k.0.clone(),
                    turno: k.1,
                    valvula: k.2,
                    variedad: p.variedad.clone().unwrap_or_default(),
                    labor: k.4.clone(),
                    dni_programado: p.dni_o_codigo.clone().unwrap_or_default(),
                    evaluador_programado: p.trabajador.clone().unwrap_or_default(),
                    lider_modulo: resolver_lider(p.lider_modulo.as_deref(), &k.0, &lider_by_mod),
                    pts_programados: pts_prog,
                    pts_ejecutados: pts_exec,
                    pts_faltantes: (pts_prog - pts_exec).max(0),
                    estado,
                    primer_envio: p_env,
                    ultimo_envio: u_env,
                });
            }
        } else if pts_exec > 0 {
            // Muestra sin definir en programación pero el evaluador sí ejecutó la válvula
            ejecutadas_corte += 1;
        } else {
            faltante.push(FaltanteRow {
                semana: p.semana.clone().unwrap_or_else(|| format!("Sem {}", sem_eval)),
                dia_programado: p.dia_programado.clone().unwrap_or_default(),
                fecha_programada: p.fecha_programada.clone().unwrap_or_default(),
                modulo: k.0.clone(),
                turno: k.1,
                valvula: k.2,
                variedad: p.variedad.clone().unwrap_or_default(),
                labor: k.4.clone(),
                dni_programado: p.dni_o_codigo.clone().unwrap_or_default(),
                evaluador_programado: p.trabajador.clone().unwrap_or_default(),
                lider_modulo: resolver_lider(p.lider_modulo.as_deref(), &k.0, &lider_by_mod),
                pts_programados: 0,
                pts_ejecutados: 0,
                pts_faltantes: 1,
                estado: "No ejecutada (Muestra sin definir)".to_string(),
                primer_envio: String::new(),
                ultimo_envio: String::new(),
            });
        }
    }

    // 1b. FALTANTE PARCIAL ANTES DEL CORTE HORARIO:
    // Si una válvula está programada para HOY (antes de 17:30/18:30, por lo que aún no entra en `prog_corte`)
    // pero el evaluador YA subió registros incompletos (ej. 2 de 3 puntos como M7-T4-V8), debe marcarse
    // inmediatamente como Incompleta / Secuencia incompleta en Faltantes.
    for (k, rows) in &exec_by_key_global {
        if prog_corte_keys.contains(k) {
            continue;
        }
        let Some(plist) = prog_by_key.get(k) else {
            continue;
        };
        let Some(p0) = plist.first().copied() else {
            continue;
        };
        let Some(pts_prog) = plist.iter().filter_map(|p| pts_prog_definidos(p)).max() else {
            continue;
        };
        let uniq_ptos: HashSet<i32> = rows.iter().filter_map(|r| r.punto).collect();
        let pts_exec = uniq_ptos.len() as i32;
        let secuencia_ok = (1..=pts_prog).all(|expected| uniq_ptos.contains(&expected));
        if pts_exec < pts_prog || !secuencia_ok {
            let estado = if pts_exec >= pts_prog && !secuencia_ok {
                "Secuencia incompleta".to_string()
            } else {
                "Incompleta".to_string()
            };
            let (p_env, u_env) = rango_envio(Some(rows));
            faltante.push(FaltanteRow {
                semana: p0.semana.clone().unwrap_or_else(|| format!("Sem {}", sem_eval)),
                dia_programado: p0.dia_programado.clone().unwrap_or_default(),
                fecha_programada: p0.fecha_programada.clone().unwrap_or_default(),
                modulo: k.0.clone(),
                turno: k.1,
                valvula: k.2,
                variedad: p0.variedad.clone().unwrap_or_default(),
                labor: k.4.clone(),
                dni_programado: p0.dni_o_codigo.clone().unwrap_or_default(),
                evaluador_programado: p0.trabajador.clone().unwrap_or_default(),
                lider_modulo: resolver_lider(p0.lider_modulo.as_deref(), &k.0, &lider_by_mod),
                pts_programados: pts_prog,
                pts_ejecutados: pts_exec,
                pts_faltantes: (pts_prog - pts_exec).max(0),
                estado,
                primer_envio: p_env,
                ultimo_envio: u_env,
            });
        }
    }

    // 2. SOBRANTE (más registros ejecutados que los programados, respetando doble variedad por válvula;
    //    si la programación no definió muestras, NO se genera falso sobrante al evaluador)
    let mut sobrante: Vec<SobranteRow> = Vec::new();
    for (k, rows) in &exec_by_key {
        let Some(plist) = prog_by_key.get(k) else {
            continue;
        };
        let Some(pts_prog) = plist.iter().filter_map(|p| pts_prog_definidos(p)).max() else {
            continue;
        };
        let pts_exec = rows.len() as i32;
        if pts_exec > pts_prog {
            let evals: Vec<String> = rows
                .iter()
                .filter_map(|r| r.nombres.clone())
                .collect::<HashSet<_>>()
                .into_iter()
                .collect();
            let fechas: Vec<String> = rows
                .iter()
                .filter_map(|r| r.fecha.clone())
                .collect::<HashSet<_>>()
                .into_iter()
                .collect();
            let dias: Vec<String> = rows
                .iter()
                .filter_map(|r| {
                    r.fecha
                        .as_deref()
                        .and_then(extraer_solo_fecha)
                        .map(|d| crate::norm::num_a_dia_es(d.weekday().num_days_from_monday() + 1).to_string())
                })
                .collect::<HashSet<_>>()
                .into_iter()
                .collect();
            let row_sem = rows.first().and_then(|r| r.semana_num());
            let p_sobr = plist
                .iter()
                .copied()
                .filter(|p| row_sem.map(|s| p.semana_num == Some(s)).unwrap_or(true))
                .max_by_key(|p| p.fecha_programada.as_deref().and_then(extraer_solo_fecha))
                .unwrap_or(plist[0]);
            let lid = resolver_lider(p_sobr.lider_modulo.as_deref(), &k.0, &lider_by_mod);
            let (p_env, u_env) = rango_envio(Some(rows));
            sobrante.push(SobranteRow {
                semana: rows[0].semana.clone().unwrap_or_else(|| format!("Sem {}", sem_eval)),
                modulo: k.0.clone(),
                turno: k.1,
                valvula: k.2,
                variedad: rows[0].variedad.clone().unwrap_or_default(),
                labor: k.4.clone(),
                pts_programados: pts_prog,
                pts_ejecutados: pts_exec,
                excedente: pts_exec - pts_prog,
                evaluadores: evals.join(" / "),
                lider_modulo: lid,
                fechas: fechas.join(", "),
                dia: dias.join(", "),
                primer_envio: p_env,
                ultimo_envio: u_env,
                row_ids: rows.iter().filter_map(|r| r.row_id).collect(),
            });
        }
    }

    // 3. FUERA DE FECHA, 4. VÁLVULA SIN PROG. / DÍA FUTURO, 5. EVALUADOR NO ASIGNADO
    let mut fuera_fecha: Vec<FueraFechaRow> = Vec::new();
    let mut valv_futuro: Vec<ValvSinProgRow> = Vec::new();
    let mut eval_no_asignado: Vec<EvalNoAsignadoRow> = Vec::new();

    for r in datos {
        let row_id = r.row_id.unwrap_or(0);
        let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
        let k = (
            r.modulo_norm(),
            r.turno.unwrap_or(0),
            r.valvula.unwrap_or(0),
            var_k.clone(),
            r.labor_norm().to_string(),
        );
        let f_eval_d = r.fecha.as_deref().and_then(extraer_solo_fecha);
        let dia_eval_lbl = f_eval_d
            .map(|d| crate::norm::num_a_dia_es(d.weekday().num_days_from_monday() + 1).to_string())
            .or_else(|| r.dia.clone())
            .unwrap_or_default();
        let f_sub_dt = r
            .fecha_subida
            .as_deref()
            .and_then(parsear_fecha_hora_subida)
            .or_else(|| f_eval_d.and_then(|d| d.and_hms_opt(12, 0, 0)));

        // 3a. Sin Fecha Registro / Subida en lote subido
        if r.origen_lote == Some(true)
            && (r.evaluacion_fecha.as_deref().unwrap_or("").trim().is_empty()
                || r.fecha_subida.as_deref().unwrap_or("").trim().is_empty())
        {
            valv_futuro.push(ValvSinProgRow {
                row_id,
                semana: r.semana.clone().unwrap_or_default(),
                fecha: r.fecha.clone().unwrap_or_default(),
                dia: dia_eval_lbl.clone(),
                modulo: k.0.clone(),
                turno: k.1,
                valvula: k.2,
                punto: r.punto.unwrap_or(0),
                variedad: r.variedad.clone().unwrap_or_default(),
                labor: k.4.clone(),
                dni: r.dni.clone().unwrap_or_default(),
                nombres: r.nombres.clone().unwrap_or_default(),
                lider_modulo: String::new(),
                tipo_incidencia: "Sin Fecha Registro/Subida".to_string(),
                detalle: "Falta timestamp de evaluación o subida en el lote".to_string(),
            });
        }

        // 3b. Fecha futura respecto a hoy
        if let Some(fe) = f_eval_d {
            if fe > hoy {
                valv_futuro.push(ValvSinProgRow {
                    row_id,
                    semana: r.semana.clone().unwrap_or_default(),
                    fecha: r.fecha.clone().unwrap_or_default(),
                    dia: dia_eval_lbl.clone(),
                    modulo: k.0.clone(),
                    turno: k.1,
                    valvula: k.2,
                    punto: r.punto.unwrap_or(0),
                    variedad: r.variedad.clone().unwrap_or_default(),
                    labor: k.4.clone(),
                    dni: r.dni.clone().unwrap_or_default(),
                    nombres: r.nombres.clone().unwrap_or_default(),
                    lider_modulo: String::new(),
                    tipo_incidencia: "Día Futuro".to_string(),
                    detalle: format!("Fecha de evaluación ({}) posterior a hoy ({})", fe, hoy),
                });
            }
        }

        // 3c. Validación contra catálogo KMZ + programación (soporta doble variedad y sugiere turnos/variedades correctos del KMZ)
        let code_mtv = homologar_codigo_mapa_acp(&format!("M{}-T{}-V{}", k.0, k.1, k.2));
        let in_prog = prog_by_key.contains_key(&k);
        let prog_vars_here = prog_vars_by_mtv.get(&(k.0.clone(), k.1, k.2));
        if !kmz_valvulas.is_empty() {
            if let Some(kmz_vars) = kmz_valvulas.get(&code_mtv) {
                let var_ing = r.variedad.as_deref().unwrap_or("");
                let matches_kmz = kmz_vars
                    .iter()
                    .any(|kv| normalizar_variedad_clave(kv) == var_k);
                let matches_prog = prog_vars_here
                    .map(|pv| pv.contains(&var_k))
                    .unwrap_or(false);
                if !kmz_vars.is_empty() && !var_k.is_empty() && !matches_kmz && !matches_prog {
                    let mut valid_list: Vec<String> = kmz_vars.iter().cloned().collect();
                    valid_list.sort();
                    valv_futuro.push(ValvSinProgRow {
                        row_id,
                        semana: r.semana.clone().unwrap_or_default(),
                        fecha: r.fecha.clone().unwrap_or_default(),
                        dia: dia_eval_lbl.clone(),
                        modulo: k.0.clone(),
                        turno: k.1,
                        valvula: k.2,
                        punto: r.punto.unwrap_or(0),
                        variedad: r.variedad.clone().unwrap_or_default(),
                        labor: k.4.clone(),
                        dni: r.dni.clone().unwrap_or_default(),
                        nombres: r.nombres.clone().unwrap_or_default(),
                        lider_modulo: String::new(),
                        tipo_incidencia: "Variedad Inválida".to_string(),
                        detalle: format!(
                            "Ingresado '{}' · KMZ espera: {}",
                            var_ing,
                            valid_list.join(" / ")
                        ),
                    });
                }
            } else if !in_prog && prog_vars_here.is_none() {
                let pref_m = format!("M{}-T", k.0);
                let suf_v = format!("-V{}", k.2);
                let mut sugerencias: Vec<String> = kmz_valvulas
                    .iter()
                    .filter(|(ck, _)| ck.starts_with(&pref_m) && ck.ends_with(&suf_v))
                    .map(|(ck, vs)| {
                        let vs_s: Vec<String> = vs.iter().cloned().collect();
                        format!("{} ({})", ck, vs_s.join("/"))
                    })
                    .collect();
                sugerencias.sort();
                let sug_txt = if sugerencias.is_empty() {
                    format!("Código {} no existe en KMZ ni en programación", code_mtv)
                } else {
                    format!(
                        "{} no existe en KMZ · Mapa sugiere: {}",
                        code_mtv,
                        sugerencias.into_iter().take(3).collect::<Vec<_>>().join(", ")
                    )
                };
                valv_futuro.push(ValvSinProgRow {
                    row_id,
                    semana: r.semana.clone().unwrap_or_default(),
                    fecha: r.fecha.clone().unwrap_or_default(),
                    dia: dia_eval_lbl.clone(),
                    modulo: k.0.clone(),
                    turno: k.1,
                    valvula: k.2,
                    punto: r.punto.unwrap_or(0),
                    variedad: r.variedad.clone().unwrap_or_default(),
                    labor: k.4.clone(),
                    dni: r.dni.clone().unwrap_or_default(),
                    nombres: r.nombres.clone().unwrap_or_default(),
                    lider_modulo: String::new(),
                    tipo_incidencia: "Ubicación Inválida".to_string(),
                    detalle: sug_txt,
                });
                continue;
            }
        }

        let Some(plist) = prog_by_key.get(&k) else {
            valv_futuro.push(ValvSinProgRow {
                row_id,
                semana: r.semana.clone().unwrap_or_default(),
                fecha: r.fecha.clone().unwrap_or_default(),
                dia: dia_eval_lbl.clone(),
                modulo: k.0.clone(),
                turno: k.1,
                valvula: k.2,
                punto: r.punto.unwrap_or(0),
                variedad: r.variedad.clone().unwrap_or_default(),
                labor: k.4.clone(),
                dni: r.dni.clone().unwrap_or_default(),
                nombres: r.nombres.clone().unwrap_or_default(),
                lider_modulo: String::new(),
                tipo_incidencia: "Válvula sin Programación".to_string(),
                detalle: "No existe en la programación semanal".to_string(),
            });
            continue;
        };

        // Seleccionar la programación más relevante si hay múltiples entradas para la misma válvula:
        // primero acotar a la misma semana de la evaluación (si aplica), luego priorizar DNI coincidente o fecha más tardía.
        let dni_exec_tmp = r.dni.as_deref().unwrap_or("").trim();
        let r_sem = r.semana_num();
        let plist_sem: Vec<&ProgramacionRow> = if let Some(rs) = r_sem {
            let m: Vec<&ProgramacionRow> = plist
                .iter()
                .copied()
                .filter(|p| p.semana_num == Some(rs))
                .collect();
            if m.is_empty() { plist.clone() } else { m }
        } else {
            plist.clone()
        };
        let p0 = plist_sem
            .iter()
            .copied()
            .find(|p| p.dni_o_codigo.as_deref().map(|d| d.trim()) == Some(dni_exec_tmp))
            .or_else(|| {
                plist_sem
                    .iter()
                    .copied()
                    .max_by_key(|p| p.fecha_programada.as_deref().and_then(extraer_solo_fecha))
            })
            .unwrap_or(plist_sem[0]);

        // Si el día programado NO tiene LIDER DE TURNO en la columna D del Excel, registrarlo como error de Líder ("Sin Líder de Turno")
        let lider_p0_valido = p0.lider_modulo.as_deref().map(es_lider_valido).unwrap_or(false);
        if !lider_p0_valido {
            valv_futuro.push(ValvSinProgRow {
                row_id,
                semana: r.semana.clone().unwrap_or_default(),
                fecha: r.fecha.clone().unwrap_or_default(),
                dia: dia_eval_lbl.clone(),
                modulo: k.0.clone(),
                turno: k.1,
                valvula: k.2,
                punto: r.punto.unwrap_or(0),
                variedad: r.variedad.clone().unwrap_or_default(),
                labor: k.4.clone(),
                dni: r.dni.clone().unwrap_or_default(),
                nombres: r.nombres.clone().unwrap_or_default(),
                lider_modulo: "Sin líder de turno".to_string(),
                tipo_incidencia: "Sin Líder de Turno".to_string(),
                detalle: format!(
                    "Programado para {} sin Líder de Turno asignado en Excel (col. D)",
                    p0.dia_programado.as_deref().unwrap_or("el día")
                ),
            });
        }

        // Si el líder programó la válvula pero dejó M. flores / M. fases vacío, contar como error de Líder ("Sin Muestra Programada")
        if plist_sem.iter().filter_map(|p| pts_prog_definidos(p)).next().is_none() {
            valv_futuro.push(ValvSinProgRow {
                row_id,
                semana: r.semana.clone().unwrap_or_default(),
                fecha: r.fecha.clone().unwrap_or_default(),
                dia: dia_eval_lbl.clone(),
                modulo: k.0.clone(),
                turno: k.1,
                valvula: k.2,
                punto: r.punto.unwrap_or(0),
                variedad: r.variedad.clone().unwrap_or_default(),
                labor: k.4.clone(),
                dni: r.dni.clone().unwrap_or_default(),
                nombres: r.nombres.clone().unwrap_or_default(),
                lider_modulo: resolver_lider(p0.lider_modulo.as_deref(), &k.0, &lider_by_mod),
                tipo_incidencia: "Sin Muestra Programada".to_string(),
                detalle: "Ejecutado con programación sin muestras definidas (M. flores / M. fases vacío)".to_string(),
            });
        }
        let f_prog_d = p0.fecha_programada.as_deref().and_then(extraer_solo_fecha);

        // Regla Reevaluado en Otro Día (si ya existía ejecución en su fecha programada y aparece en otra fecha)
        if let (Some(fp), Some(fe)) = (f_prog_d, f_eval_d) {
            if fe != fp {
                let ya_ejecutado_en_dia_prog = exec_by_key
                    .get(&k)
                    .map(|rows| {
                        rows.iter()
                            .any(|x| x.fecha.as_deref().and_then(extraer_solo_fecha) == Some(fp))
                    })
                    .unwrap_or(false);
                if ya_ejecutado_en_dia_prog {
                    valv_futuro.push(ValvSinProgRow {
                        row_id,
                        semana: r.semana.clone().unwrap_or_default(),
                        fecha: r.fecha.clone().unwrap_or_default(),
                        dia: dia_eval_lbl.clone(),
                        modulo: k.0.clone(),
                        turno: k.1,
                        valvula: k.2,
                        punto: r.punto.unwrap_or(0),
                        variedad: r.variedad.clone().unwrap_or_default(),
                        labor: k.4.clone(),
                        dni: r.dni.clone().unwrap_or_default(),
                        nombres: r.nombres.clone().unwrap_or_default(),
                        lider_modulo: String::new(),
                        tipo_incidencia: "Reevaluado en Otro Día".to_string(),
                        detalle: format!("Ya ejecutada el {} y reingresada el {}", fp, fe),
                    });
                }
            }
        }

        let lider_mod = resolver_lider(p0.lider_modulo.as_deref(), &k.0, &lider_by_mod);

        // Regla ACP Fuera de Fecha: corte 17:30 (Con Equipo) o 18:30 (Sin Equipo), formato exacto R (+X min / +Xh YYm)
        if let Some(fp) = f_prog_d {
            let tiene_eq = master_dni
                .get(dni_exec_tmp)
                .map(|info| info.tiene_equipo)
                .unwrap_or(false);
            let h_corte = if tiene_eq {
                NaiveTime::from_hms_opt(17, 30, 0).unwrap()
            } else {
                NaiveTime::from_hms_opt(18, 30, 0).unwrap()
            };
            let eq_lbl = if tiene_eq { "Sí (17:30)" } else { "No (18:30)" };
            let limite = fp.and_time(h_corte);
            let mut motivo = None;
            let mut retraso_h = 0.0;
            let mut retraso_txt = String::new();

            if let Some(fsub) = f_sub_dt {
                if fsub > limite {
                    let diff_secs = (fsub - limite).num_seconds().max(1);
                    let diff_mins = (diff_secs as f64) / 60.0;
                    retraso_h = ((diff_mins / 60.0) * 100.0).round() / 100.0;
                    retraso_txt = if diff_mins < 60.0 {
                        format!("+{} min", (diff_mins.round() as i64).max(1))
                    } else {
                        let hrs = (diff_mins / 60.0).floor() as i64;
                        let rem_m = (diff_mins % 60.0).round() as i64;
                        format!("+{}h {:02}m", hrs, rem_m)
                    };
                    motivo = Some(if fsub.date() > fp {
                        format!("Subido día posterior al programado ({})", retraso_txt)
                    } else {
                        format!("Subido después de las {} ({})", h_corte.format("%H:%M"), retraso_txt)
                    });
                }
            } else if let Some(fe) = f_eval_d {
                if fe > fp {
                    retraso_h = ((fe - fp).num_days() * 24) as f64;
                    retraso_txt = "Fuera de día".to_string();
                    motivo = Some(format!(
                        "Evaluado fuera de día programado (Prog: {}, Eval: {})",
                        p0.dia_programado.as_deref().unwrap_or(""),
                        dia_eval_lbl
                    ));
                }
            }

            if let Some(m) = motivo {
                fuera_fecha.push(FueraFechaRow {
                    row_id,
                    semana: r.semana.clone().unwrap_or_default(),
                    fecha_eval: r.fecha.clone().unwrap_or_default(),
                    dia_eval: dia_eval_lbl.clone(),
                    fecha_subida: r.fecha_subida.clone().unwrap_or_default(),
                    fecha_programada: p0.fecha_programada.clone().unwrap_or_default(),
                    dia_programado: p0.dia_programado.clone().unwrap_or_default(),
                    equipo: eq_lbl.to_string(),
                    lider_modulo: lider_mod.clone(),
                    modulo: k.0.clone(),
                    turno: k.1,
                    valvula: k.2,
                    punto: r.punto.unwrap_or(0),
                    variedad: r.variedad.clone().unwrap_or_default(),
                    labor: k.4.clone(),
                    dni: r.dni.clone().unwrap_or_default(),
                    nombres: r.nombres.clone().unwrap_or_default(),
                    motivo: m,
                    retraso_horas: retraso_h,
                    retraso_txt,
                });
            }
        }

        // Regla Evaluador No Asignado (paridad 1:1 con `programaciones_engine.R:4605-4620`)
        let dni_exec = r.dni.as_deref().unwrap_or("").trim();
        let dnis_prog: Vec<&str> = plist_sem
            .iter()
            .filter_map(|p| p.dni_o_codigo.as_deref())
            .map(|s| s.trim())
            .filter(|s| !s.is_empty())
            .collect();
        if !dni_exec.is_empty() && !dnis_prog.is_empty() && !dnis_prog.contains(&dni_exec) {
            let dni_prog_str = dnis_prog.join(" / ");
            // Resolver nombre real del programado desde `master_dni` (+ histórico); si no existe -> "No registrado"
            let nom_prog_raw = p0.trabajador.clone().unwrap_or_default();
            let nom_prog_resolved = if nom_prog_raw.trim().is_empty()
                || nom_prog_raw.trim().chars().all(|c| c.is_ascii_digit())
            {
                dnis_prog
                    .first()
                    .and_then(|d| master_dni.get(*d))
                    .map(|info| info.nombre_completo.clone())
                    .filter(|s| !s.trim().is_empty() && !s.trim().chars().all(|c| c.is_ascii_digit()))
                    .unwrap_or_else(|| "No registrado".to_string())
            } else {
                nom_prog_raw
            };
            let motivo_err = format!(
                "Evaluador no asignado (Programado: {} · DNI {})",
                nom_prog_resolved, dni_prog_str
            );
            eval_no_asignado.push(EvalNoAsignadoRow {
                row_id,
                categoria_error: "Mala Programación (Líder)".to_string(),
                lider_modulo: lider_mod,
                semana: r.semana.clone().unwrap_or_default(),
                fecha: r.fecha.clone().unwrap_or_default(),
                dia: dia_eval_lbl,
                dia_programado: p0.dia_programado.clone().unwrap_or_else(|| "Sin programación".to_string()),
                modulo: k.0.clone(),
                turno: k.1,
                valvula: k.2,
                punto: r.punto.unwrap_or(0),
                variedad: r.variedad.clone().unwrap_or_default(),
                labor: k.4.clone(),
                dni_ejecutor: dni_exec.to_string(),
                nombre_ejecutor: r.nombres.clone().unwrap_or_default(),
                dni_programado: dni_prog_str,
                nombre_programado: nom_prog_resolved,
                motivo_error: motivo_err,
            });
        }
    }

    // 6. RESUMEN FASE 1 POR EVALUADOR (conteo por VÁLVULA única M-T-V en cada categoría; el detalle conserva labor/punto)
    type ValvKey = (String, i32, i32);
    let mut res_map: HashMap<String, ResumenF1Row> = HashMap::new();
    let mut mods_map: HashMap<String, HashSet<String>> = HashMap::new();
    let mut liders_map: HashMap<String, std::collections::BTreeSet<String>> = HashMap::new();
    let mut falt_valvs: HashMap<String, HashSet<ValvKey>> = HashMap::new();
    let mut sobr_valvs: HashMap<String, HashSet<ValvKey>> = HashMap::new();
    let mut ff_valvs: HashMap<String, HashSet<ValvKey>> = HashMap::new();
    let mut ubic_valvs: HashMap<String, HashSet<ValvKey>> = HashMap::new();

    fn touch(
        res_map: &mut HashMap<String, ResumenF1Row>,
        mods_map: &mut HashMap<String, HashSet<String>>,
        liders_map: &mut HashMap<String, std::collections::BTreeSet<String>>,
        dni: &str,
        nom: &str,
        m: &str,
        lid: &str,
    ) -> String {
        let key = if dni.is_empty() { nom.to_string() } else { dni.to_string() };
        if !m.is_empty() {
            mods_map.entry(key.clone()).or_default().insert(m.to_string());
        }
        if es_lider_valido(lid) {
            liders_map.entry(key.clone()).or_default().insert(lid.trim().to_string());
        }
        res_map.entry(key.clone()).or_insert_with(|| ResumenF1Row {
            dni: dni.to_string(),
            evaluador: if nom.is_empty() { dni.to_string() } else { nom.to_string() },
            lider_modulo: String::new(),
            modulos: String::new(),
            faltantes: 0,
            sobrantes: 0,
            sin_programacion: 0,
            fuera_fecha: 0,
            valv_sin_prog: 0,
            eval_no_asignado: 0,
            total_incidencias: 0,
        });
        key
    }

    for f in &faltante {
        let k_ev = touch(&mut res_map, &mut mods_map, &mut liders_map, &f.dni_programado, &f.evaluador_programado, &f.modulo, &f.lider_modulo);
        falt_valvs.entry(k_ev).or_default().insert((f.modulo.clone(), f.turno, f.valvula));
    }
    for s in &sobrante {
        let k = (s.modulo.clone(), s.turno, s.valvula, normalizar_variedad_clave(&s.variedad), s.labor.clone());
        if let Some(rows) = exec_by_key.get(&k) {
            let mut seen_evals: HashSet<String> = HashSet::new();
            for r in rows {
                let dni = r.dni.as_deref().unwrap_or("").trim();
                let nom = r.nombres.as_deref().unwrap_or("").trim();
                let ek = if dni.is_empty() { nom.to_string() } else { dni.to_string() };
                if seen_evals.insert(ek) {
                    let k_ev = touch(&mut res_map, &mut mods_map, &mut liders_map, dni, nom, &s.modulo, &s.lider_modulo);
                    sobr_valvs.entry(k_ev).or_default().insert((s.modulo.clone(), s.turno, s.valvula));
                }
            }
        }
    }
    for ff in &fuera_fecha {
        let k_ev = touch(&mut res_map, &mut mods_map, &mut liders_map, &ff.dni, &ff.nombres, &ff.modulo, &ff.lider_modulo);
        ff_valvs.entry(k_ev).or_default().insert((ff.modulo.clone(), ff.turno, ff.valvula));
    }
    for vs in &mut valv_futuro {
        vs.lider_modulo = resolver_lider(Some(&vs.lider_modulo), &vs.modulo, &lider_by_mod);
    }
    for vs in &valv_futuro {
        // "Válvula sin Programación", "Sin Muestra Programada" y "Sin Líder de Turno" corresponden a errores de Líderes (Bloque 02)
        if matches!(
            vs.tipo_incidencia.as_str(),
            "Válvula sin Programación" | "Sin Muestra Programada" | "Sin Líder de Turno"
        ) {
            continue;
        }
        let k_ev = touch(&mut res_map, &mut mods_map, &mut liders_map, &vs.dni, &vs.nombres, &vs.modulo, &vs.lider_modulo);
        ubic_valvs.entry(k_ev).or_default().insert((vs.modulo.clone(), vs.turno, vs.valvula));
    }
    for (k, row) in &mut res_map {
        row.faltantes = falt_valvs.get(k).map(|s| s.len()).unwrap_or(0);
        row.sobrantes = sobr_valvs.get(k).map(|s| s.len()).unwrap_or(0);
        row.fuera_fecha = ff_valvs.get(k).map(|s| s.len()).unwrap_or(0);
        row.valv_sin_prog = ubic_valvs.get(k).map(|s| s.len()).unwrap_or(0);
        row.total_incidencias =
            row.faltantes + row.sobrantes + row.fuera_fecha + row.valv_sin_prog;
        if let Some(ms) = mods_map.get(k) {
            let mut v: Vec<String> = ms.iter().cloned().collect();
            v.sort();
            row.modulos = v.join(", ");
            let entry = liders_map.entry(k.clone()).or_default();
            if entry.is_empty() {
                for m_item in &v {
                    let resolved = resolver_lider(None, m_item, &lider_by_mod);
                    if es_lider_valido(&resolved) {
                        entry.insert(resolved);
                    }
                }
            }
        }
        if let Some(lids) = liders_map.get(k) {
            if !lids.is_empty() {
                row.lider_modulo = lids.iter().cloned().collect::<Vec<_>>().join(" / ");
            }
        }
        if row.lider_modulo.is_empty() {
            row.lider_modulo = "—".to_string();
        }
    }
    let mut resumen_f1: Vec<ResumenF1Row> = res_map.into_values().collect();
    resumen_f1.sort_by(|a, b| b.total_incidencias.cmp(&a.total_incidencias));

    let n_prog = prog_corte_keys.len();
    let pct_avance = if n_prog > 0 {
        ((ejecutadas_corte as f64 / n_prog as f64) * 1000.0).round() / 10.0
    } else {
        100.0
    };

    let kpis = vec![
        KpiCard {
            label: "Avance vs Corte".into(),
            value: format!("{:.1}%", pct_avance),
            sub: format!("{} / {} válvulas", ejecutadas_corte, n_prog),
            tone: if pct_avance >= 95.0 { "success" } else if pct_avance >= 80.0 { "warn" } else { "danger" }.into(),
        },
        KpiCard {
            label: "Faltantes".into(),
            value: faltante.len().to_string(),
            sub: "Válvulas pendientes / incompletas".into(),
            tone: if faltante.is_empty() { "success" } else { "danger" }.into(),
        },
        KpiCard {
            label: "Fuera de Fecha".into(),
            value: fuera_fecha.len().to_string(),
            sub: "Subidas tras 18:30 o día posterior".into(),
            tone: if fuera_fecha.is_empty() { "success" } else { "warn" }.into(),
        },
        KpiCard {
            label: "Sobrantes".into(),
            value: sobrante.len().to_string(),
            sub: "Más puntos que lo programado".into(),
            tone: if sobrante.is_empty() { "neutral" } else { "warn" }.into(),
        },
        KpiCard {
            label: "Sin Prog. / Futuro".into(),
            value: valv_futuro.len().to_string(),
            sub: format!("{} eval. no asignado", eval_no_asignado.len()),
            tone: if valv_futuro.is_empty() && eval_no_asignado.is_empty() { "success" } else { "danger" }.into(),
        },
    ];

    // Solo bloquean errores de ejecución en campo: Faltantes, Sobrantes y Ubicación/Variedad/Futuro.
    // Errores del Líder (Eval. No Asignado, Válvula sin Programación, Sin Muestra Programada, Sin Líder de Turno) y Fuera de Fecha NO bloquean.
    let n_ubic_var_fut = valv_futuro
        .iter()
        .filter(|r| {
            !matches!(
                r.tipo_incidencia.as_str(),
                "Válvula sin Programación" | "Sin Muestra Programada" | "Sin Líder de Turno"
            )
        })
        .count();
    let n_bloqueantes = faltante.len() + sobrante.len() + n_ubic_var_fut;

    ValidacionF1Payload {
        kpis,
        faltante,
        sobrante,
        fuera_fecha,
        valv_futuro,
        eval_no_asignado,
        resumen_f1,
        n_programado_corte: n_prog,
        n_ejecutado_valvulas: ejecutadas_corte,
        pct_avance,
        n_bloqueantes,
    }
}
