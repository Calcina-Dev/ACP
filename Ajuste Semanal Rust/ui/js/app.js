const invoke = window.__TAURI__?.core?.invoke
  ? (cmd, args) => window.__TAURI__.core.invoke(cmd, args)
  : async () => { throw new Error('Tauri runtime no disponible'); };

const STATE = {
  bootstrap: null,
  activeTab: 'detalle',
  modoVista: 'ajustado',
  resAlcance: 'toda',
  resForma: 'variedad',
  resModo: 'ajustado', // 'ajustado' | 'comparativo'
  compEnfoque: 'escenario_vs_real',
  compEscenariosSel: ['__actual__'],
  fenoUnit: 'kgha',
  concilFiltro: 'inconsistencias',
  agruparPor: ['Sector', 'Módulo', 'Turno', 'Variedad', 'Tipo', 'Breeder'],
  destFase: 'VERDE_F1',
  destRankMode: 'todos',
  allEscenarios: [],
  detalleData: null,
  resumenData: null,
  compData: null,
  fenoData: null,
  concilData: null,
  destrabeData: null,
  rutasData: null,
  mapInstance: null,
  mapVista: 'real',
  mapColorMode: 'dia',
  mapSatVisible: true,
  mapMarkers: [],
  geojsonCache: null,
  cellsGeoCache: null,
  modulosGeoCache: null,
  labelsGeoCache: null,
  editCtx: null,
  editMode: 'kg',
  kghaCtx: null,
};

const fmtNum = (v, dec = 0) => {
  if (v === null || v === undefined || Number.isNaN(Number(v))) return '-';
  return Number(v).toLocaleString('en-US', {
    minimumFractionDigits: dec,
    maximumFractionDigits: dec,
  });
};

const fmtPct = (v, dec = 1) => {
  if (v === null || v === undefined || Number.isNaN(Number(v))) return '-';
  return `${Number(v).toFixed(dec)}%`;
};

function showToast(msg) {
  const el = document.getElementById('toast');
  el.textContent = msg;
  el.classList.add('show');
  setTimeout(() => el.classList.remove('show'), 3200);
}

function openModal(id) { document.getElementById(id)?.classList.add('open'); }
function closeModal(id) { document.getElementById(id)?.classList.remove('open'); }
window.closeModal = closeModal;

function getFilters(extra = {}) {
  const valArr = (id) => {
    const v = document.getElementById(id)?.value;
    return v ? [v] : [];
  };
  return {
    campana: document.getElementById('f-campana').value || '2026',
    semana: parseInt(document.getElementById('f-semana').value || '51', 10),
    breeder: valArr('f-breeder'),
    grupo: valArr('f-grupo'),
    modulo: valArr('f-modulo'),
    turno: valArr('f-turno'),
    variedad: valArr('f-variedad'),
    modo_vista: STATE.modoVista,
    dia_desde: document.getElementById('aj-desde')?.value || 'Martes',
    dia_hasta: document.getElementById('aj-hasta')?.value || 'Viernes',
    agrupar_por: STATE.agruparPor,
    escenario_id: '__actual__',
    comparar_real: STATE.resModo === 'comparativo',
    enfoque_comp: STATE.compEnfoque,
    termino_comp: document.getElementById('comp-termino')?.value || 'todos',
    pasada: document.getElementById('comp-pasada')?.value || 'todas',
    criterio_comp: document.getElementById('comp-criterio')?.value || 'todos',
    metrica_comp: document.getElementById('comp-metrica')?.value || 'kilos',
    escenarios_comp: STATE.compEscenariosSel,
    turno_destrabe: document.getElementById('f-dest-turno')?.value || '',
    fase_maduracion: STATE.destFase,
    ...extra,
  };
}

function fillSelect(id, items, defaultLabel = null) {
  const el = document.getElementById(id);
  if (!el) return;
  const prev = el.value;
  el.innerHTML = '';
  if (defaultLabel !== null) {
    const opt = document.createElement('option');
    opt.value = '';
    opt.textContent = defaultLabel;
    el.appendChild(opt);
  }
  items.forEach((it) => {
    const opt = document.createElement('option');
    opt.value = it;
    opt.textContent = it;
    el.appendChild(opt);
  });
  if (prev && items.includes(prev)) {
    el.value = prev;
  } else {
    el.value = '';
  }
}

function syncCascadingFilters() {
  const cat = STATE.bootstrap?.filter_catalog || [];
  if (cat.length === 0) return;
  const camp = document.getElementById('f-campana')?.value || STATE.bootstrap?.default_campana || '2026';
  const curBr = document.getElementById('f-breeder')?.value || '';
  const curGr = document.getElementById('f-grupo')?.value || '';
  const curMo = document.getElementById('f-modulo')?.value || '';
  const curTu = document.getElementById('f-turno')?.value || '';
  const curVa = document.getElementById('f-variedad')?.value || '';

  const base = cat.filter((r) => r.campana === camp);
  const sortMod = (arr) => [...new Set(arr.filter(Boolean))].sort((a, b) => {
    const na = parseFloat(a) || 999;
    const nb = parseFloat(b) || 999;
    return na !== nb ? na - nb : a.localeCompare(b);
  });
  const sortTur = (arr) => [...new Set(arr.filter(Boolean))].sort((a, b) => (parseInt(a, 10) || 999) - (parseInt(b, 10) || 999));
  const sortAlpha = (arr) => [...new Set(arr.filter(Boolean))].sort();

  const matchEx = (r, skip) =>
    (skip === 'br' || !curBr || r.breeder === curBr) &&
    (skip === 'gr' || !curGr || r.grupo === curGr) &&
    (skip === 'mo' || !curMo || r.modulo === curMo) &&
    (skip === 'tu' || !curTu || r.turno === curTu) &&
    (skip === 'va' || !curVa || r.variedad === curVa);

  const progsOrden = STATE.bootstrap?.programas || [];
  const progsSet = new Set(base.filter((r) => matchEx(r, 'br')).map((r) => r.breeder).filter(Boolean));
  const programas = [
    ...progsOrden.filter((p) => progsSet.has(p)),
    ...[...progsSet].filter((p) => !progsOrden.includes(p)).sort(),
  ];
  const grupos = sortAlpha(base.filter((r) => matchEx(r, 'gr')).map((r) => r.grupo));
  const modulos = sortMod(base.filter((r) => matchEx(r, 'mo')).map((r) => r.modulo));
  const turnos = sortTur(base.filter((r) => matchEx(r, 'tu')).map((r) => r.turno));
  const variedades = sortAlpha(base.filter((r) => matchEx(r, 'va')).map((r) => r.variedad));

  fillSelect('f-breeder', programas, 'Todos');
  fillSelect('f-grupo', grupos, 'Todos');
  fillSelect('f-modulo', modulos, 'Todos');
  fillSelect('f-turno', turnos, 'Todos');
  fillSelect('f-variedad', variedades, 'Todas');
}

function populateSemanas(camp) {
  const sems = STATE.bootstrap?.semanas_por_campana?.[camp] || [];
  ['f-semana', 'mapa-semana'].forEach((id) => {
    const el = document.getElementById(id);
    if (!el) return;
    el.innerHTML = '';
    sems.forEach((s) => {
      const opt = document.createElement('option');
      opt.value = String(s);
      opt.textContent = `Semana ${s}`;
      el.appendChild(opt);
    });
    if (sems.length > 0) el.value = String(sems[sems.length - 1]);
  });
}

function updateMainKpis(k) {
  const realCom = k.real_comercial_kg ?? 0;
  const tb = k.kg_testblock ?? 0;
  const sinRuta = k.kg_sin_ruta ?? 0;
  const desfase = k.kg_desfase_reasig ?? 0;

  document.getElementById('kpi-real').textContent = fmtNum(k.real_sap_total_kg, 1);
  let realBadges = `<span class="kpi-badge" style="margin-top:0;">Comercial: ${fmtNum(realCom)} kg</span>`;
  if (tb > 0) realBadges += `<span class="kpi-badge" style="margin-top:0;">Testblock: ${fmtNum(tb)} kg</span>`;
  if (desfase > 0) realBadges += `<span class="kpi-badge" style="margin-top:0;">Reasig. Desfase: ${fmtNum(desfase)} kg</span>`;
  if (sinRuta > 0) realBadges += `<span class="kpi-badge kpi-badge-rose" style="margin-top:0;">Sin Ruta: ${fmtNum(sinRuta)} kg</span>`;
  let pasSub = '';
  if ((k.kg_real_2da || 0) > 0) {
    pasSub = `<div style="margin-top:3px;"><span class="kpi-badge kpi-badge-zinc" style="margin-top:0;font-size:10px;">1ª Pas: ${fmtNum(k.kg_real_1ra)} kg (${k.rend_real_1ra ? fmtNum(k.rend_real_1ra, 1) : '-'}) | 2ª Pas: ${fmtNum(k.kg_real_2da)} kg (${k.rend_real_2da ? fmtNum(k.rend_real_2da, 1) : '-'})</span></div>`;
  }
  document.getElementById('kpi-real-det').innerHTML =
    `<div style="display:flex;gap:4px;flex-wrap:wrap;margin-top:4px;">${realBadges}</div>${pasSub}`;

  document.getElementById('kpi-ajustada').textContent = fmtNum(k.ajustado_total_kg, 1);
  let ajHtml = '';
  if (k.lbl_aj_dias) {
    const realLbl = k.lbl_real_dias ? `Real (${k.lbl_real_dias}): ${fmtNum(k.kg_real_prev_aj)} kg` : '';
    const ajLbl = (k.kg_aj_2da || 0) > 0
      ? `Ajus (${k.lbl_aj_dias}): +${fmtNum(k.kg_aj_neto)} kg (1ª: ${fmtNum(k.kg_aj_1ra)} | 2ª: ${fmtNum(k.kg_aj_2da)})`
      : `Ajus (${k.lbl_aj_dias}): +${fmtNum(k.kg_aj_neto)} kg (1ª Pasada)`;
    ajHtml = `<div style="display:flex;gap:4px;flex-wrap:wrap;margin-top:4px;">
      ${realLbl ? `<span class="kpi-badge" style="margin-top:0;">${realLbl}</span>` : ''}
      <span class="kpi-badge kpi-badge-orange" style="margin-top:0;">${ajLbl}</span>
    </div>`;
  } else {
    ajHtml = `<span class="kpi-badge kpi-badge-zinc">Sin ajuste activo (100% Real)</span>`;
  }
  document.getElementById('kpi-ajustada-det').innerHTML = ajHtml;

  document.getElementById('kpi-proy').textContent = fmtNum(k.proyeccion_total_kg, 1);

  document.getElementById('kpi-area').textContent = fmtNum(k.area_total_ha, 2);
  document.getElementById('kpi-area-det').innerHTML =
    `<span class="kpi-badge">Rec: ${fmtNum(k.ha_recorrida, 1)} ha | Ajus: ${fmtNum(k.ha_ajustada || 0, 1)} ha</span>`;

  const realPct = k.real_cump_pct ?? (k.proyeccion_total_kg > 0 ? (realCom / k.proyeccion_total_kg) * 100 : 0);
  const difReal = k.diff_real_proy_kg ?? (realCom - k.proyeccion_total_kg);
  const difAj = k.diff_vs_proy_kg;
  document.getElementById('kpi-cump').textContent = fmtPct(k.cumplimiento_pct, 0);
  document.getElementById('kpi-cump-det').innerHTML =
    `<div style="display:flex;gap:4px;flex-wrap:wrap;margin-top:4px;">
      <span class="kpi-badge kpi-badge-green" style="margin-top:0;">Real: ${fmtPct(realPct)} | Ajuste: ${fmtPct(k.cumplimiento_pct, 0)}</span>
      <span class="kpi-badge kpi-badge-zinc" style="margin-top:0;">Δ Real: ${difReal > 0 ? '+' : ''}${fmtNum(difReal)} kg | Δ Ajus: ${difAj > 0 ? '+' : ''}${fmtNum(difAj)} kg</span>
    </div>`;
}

function populateEscenariosSelect(list) {
  if (Array.isArray(list)) {
    STATE.allEscenarios = list;
  }
  const f = getFilters();
  const filtrados = (STATE.allEscenarios || []).filter(
    (e) => String(e.campana) === String(f.campana) && Number(e.semana) === Number(f.semana)
  );
  ['sel-escenario-bar', 'sel-escenario-resumen', 'comp-escenario'].forEach((id) => {
    const sel = document.getElementById(id);
    if (!sel) return;
    const prevVal = sel.value;
    sel.innerHTML = '<option value="__actual__">Ajuste en Curso</option>';
    filtrados.forEach((e) => {
      const opt = document.createElement('option');
      opt.value = e.id_escenario;
      opt.textContent = e.nombre;
      sel.appendChild(opt);
    });
    sel.value = filtrados.some((e) => e.id_escenario === prevVal) ? prevVal : '__actual__';
  });
  renderMultiEscPills(filtrados);
  renderEscenariosTable(filtrados);
}

function renderMultiEscPills(filtrados) {
  const box = document.getElementById('comp-multi-esc-pills');
  if (!box) return;
  const items = [{ id_escenario: '__actual__', nombre: 'Ajuste en Curso' }, ...filtrados];
  STATE.compEscenariosSel = STATE.compEscenariosSel.filter((id) => items.some((x) => x.id_escenario === id));
  if (STATE.compEscenariosSel.length === 0) STATE.compEscenariosSel = ['__actual__'];
  box.innerHTML = items
    .map((it) => {
      const active = STATE.compEscenariosSel.includes(it.id_escenario) ? 'active' : '';
      return `<button class="multi-esc-pill ${active}" data-esc-id="${it.id_escenario}">${it.nombre}</button>`;
    })
    .join('');
  box.querySelectorAll('.multi-esc-pill').forEach((btn) => {
    btn.addEventListener('click', () => {
      const id = btn.dataset.escId;
      if (STATE.compEscenariosSel.includes(id)) {
        if (STATE.compEscenariosSel.length > 1) {
          STATE.compEscenariosSel = STATE.compEscenariosSel.filter((x) => x !== id);
        }
      } else {
        STATE.compEscenariosSel.push(id);
      }
      renderMultiEscPills(filtrados);
      loadComparativo();
    });
  });
}

async function initApp() {
  try {
    const boot = await invoke('get_bootstrap');
    STATE.bootstrap = boot;
    document.getElementById('meta-info').textContent =
      `● Datos Maestros: ${boot.meta.generado_en || 'Local'} • ${fmtNum(boot.meta.n_cosecha)} reg. SAP • ${fmtNum(boot.meta.n_valvulas)} válvulas`;

    fillSelect('f-campana', boot.campanas);
    document.getElementById('f-campana').value = boot.default_campana;
    populateSemanas(boot.default_campana);
    document.getElementById('f-semana').value = String(boot.default_semana);
    const ms = document.getElementById('mapa-semana');
    if (ms) ms.value = String(boot.default_semana);

    fillSelect('f-breeder', boot.programas, 'Todos');
    fillSelect('f-grupo', boot.grupos, 'Todos');
    fillSelect('f-modulo', boot.modulos, 'Todos');
    fillSelect('f-turno', boot.turnos || [], 'Todos');
    fillSelect('f-variedad', boot.variedades, 'Todas');
    syncCascadingFilters();

    // Parámetros
    document.getElementById('p-umbral').value = boot.parametros.umbral_avance;
    document.getElementById('menu-umbral-s1').value = boot.parametros.umbral_avance;
    document.getElementById('p-sens').value = boot.parametros.sensibilidad_floral;
    document.getElementById('p-elast').value = boot.parametros.elasticidad_frec;
    document.getElementById('p-modo').value = boot.parametros.modo_frecuencia;
    document.getElementById('menu-switch-destrabe').checked = !!boot.parametros.omitir_techo_destrabe;

    // Día inicial "Desde:" = día actual de la semana (igual que app.R)
    const diasNom = ['Lunes', 'Martes', 'Miércoles', 'Jueves', 'Viernes', 'Sábado'];
    const jsDay = new Date().getDay(); // 0=Dom, 1=Lun..6=Sab
    const diaHoy = jsDay >= 1 && jsDay <= 6 ? diasNom[jsDay - 1] : 'Lunes';
    document.getElementById('aj-desde').value = diaHoy;

    populateEscenariosSelect(boot.escenarios);
    await refreshActiveTab();

    // Sincronizar rutas de campo en vivo desde Google Sheets (sin bloquear el arranque inicial)
    syncRutasLive(boot.default_campana, boot.default_semana, false);
  } catch (err) {
    showToast(`Error al iniciar: ${err}`);
  }
}

const SYNCED_RUTAS_CACHE = new Set();
async function syncRutasLive(campana, semana, force = false) {
  const key = `${campana}|${semana}`;
  if (!force && SYNCED_RUTAS_CACHE.has(key)) return;
  try {
    const msg = await invoke('sync_rutas_en_vivo', { campana, semana });
    SYNCED_RUTAS_CACHE.add(key);
    if (force) showToast(msg);
    await refreshActiveTab();
  } catch (e) {
    if (force) showToast(`Error sincronizando rutas: ${e}`);
  }
}

async function refreshActiveTab() {
  const tab = STATE.activeTab;
  try {
    // Siempre mantenemos los 5 KPIs principales sincronizados
    const det = await invoke('get_detalle_view', { filters: getFilters() });
    STATE.detalleData = det;
    updateMainKpis(det.kpis);

    if (tab === 'detalle') renderDetalleTable();
    else if (tab === 'resumen') await loadResumen();
    else if (tab === 'comparativo') await loadComparativo();
    else if (tab === 'fenologia') await loadFenologia();
    else if (tab === 'rutas') await loadRutas();
    else if (tab === 'conciliacion') await loadConciliacion();
    else if (tab === 'destrabe') await loadDestrabe();
  } catch (err) {
    showToast(`Error cargando ${tab}: ${err}`);
  }
}

function badgeAlerta(subtipo, score) {
  if (subtipo === 'ROJA_NUEVO') return `<span class="tag tag-rose">Destrabe (${score})</span>`;
  if (subtipo === 'ROJA_COLA') return `<span class="tag tag-purple">Cola (${score})</span>`;
  if (subtipo === 'AMBAR') return `<span class="tag tag-amber">Ámbar (${score})</span>`;
  if (subtipo === 'AZUL_SOBREPROY') return `<span class="tag tag-blue">Sobreproy (${score})</span>`;
  return `<span class="tag tag-zinc">Normal</span>`;
}

// =============================================================================
// TAB 1: DETALLE SEMANAL (EXACTO A app.R — 1ª/2ª PASADA + KG/HA EDITABLE + BADGE MODO)
// =============================================================================
function renderDetalleTable() {
  const data = STATE.detalleData;
  if (!data) return;
  const badgeEl = document.getElementById('badge-modo-detalle');
  if (badgeEl) {
    if (STATE.modoVista === 'real') {
      badgeEl.textContent = 'MODO LECTURA (REAL SAP)';
      badgeEl.className = 'modo-badge modo-badge-real';
    } else {
      badgeEl.textContent = 'MODO AJUSTE (SIMULACIÓN)';
      badgeEl.className = 'modo-badge modo-badge-aj';
    }
  }

  const q = (document.getElementById('f-search').value || '').trim().toLowerCase();
  const tbody = document.querySelector('#tbl-detalle tbody');
  const dias = ['Lunes', 'Martes', 'Miércoles', 'Jueves', 'Viernes', 'Sábado'];
  const fields = ['lunes', 'martes', 'miercoles', 'jueves', 'viernes', 'sabado'];

  const filtered = data.rows.filter((r) => {
    if (!q) return true;
    return `${r.sector} ${r.modulo} ${r.turno} ${r.variedad} ${r.tipo} ${r.programa} ${r.motivo_ajuste}`.toLowerCase().includes(q);
  });

  document.getElementById('tbl-count-label').textContent = `${filtered.length} turnos mostrados`;

  tbody.innerHTML = filtered
    .map((r) => {
      const dayCells = fields
        .map((f, idx) => {
          const val = r[f];
          const orig = r[`${f}_origen`];
          const txt = orig === 'ruta' ? 'Ruta' : val > 0 ? fmtNum(val, 2) : '';
          return `<td class="num">
            <span class="cell-edit cell-${orig}"
              data-key="${r.key}" data-dia="${dias[idx]}" data-val="${val}"
              title="Clic para editar (${orig.toUpperCase()})">
              ${txt || '<span class="muted">-</span>'}
            </span>
          </td>`;
        })
        .join('');

      const isOrg = String(r.tipo || '').toLowerCase().includes('org');
      const tipoBadge = isOrg
        ? '<span class="tipo-pill tipo-pill-org">🌱 Orgánico</span>'
        : '<span class="tipo-pill tipo-pill-conv">Convencional</span>';

      const totCol = STATE.modoVista === 'real' ? r.total_sap_kg : r.total_ajustado_kg;
      const diffCls = r.diff_vs_proy_kg >= 0 ? 'text-pos' : 'text-neg';

      const khAj1 = r.kgha_aj_1ra !== null && r.kgha_aj_1ra !== undefined
        ? `<span class="kgha-editable" data-key="${r.key}" data-pas="1" title="Clic para ajustar Rendimiento 1ª Pasada">${fmtNum(r.kgha_aj_1ra, 2)}</span>`
        : `<span class="kgha-editable muted" data-key="${r.key}" data-pas="1" title="Clic para asignar Rendimiento 1ª Pasada">-</span>`;
      const khAj2 = r.kgha_aj_2da !== null && r.kgha_aj_2da !== undefined
        ? `<span class="kgha-editable" data-key="${r.key}" data-pas="2" title="Clic para ajustar Rendimiento 2ª Pasada">${fmtNum(r.kgha_aj_2da, 2)}</span>`
        : (r.variedad === 'ROCIO' ? `<span class="kgha-editable muted" data-key="${r.key}" data-pas="2" title="Clic para asignar Rendimiento 2ª Pasada">-</span>` : '');

      return `<tr>
        <td class="muted">${r.sector}</td>
        <td><b class="turno-clickable btn-diag" data-key="${r.key}" title="Clic para ver explicación y auditoría del turno">${r.modulo}</b></td>
        <td><span class="turno-clickable btn-diag" data-key="${r.key}" title="Clic para ver explicación y auditoría del turno">${r.turno}</span></td>
        <td><b class="turno-clickable btn-diag" data-key="${r.key}" title="Clic para ver explicación y auditoría del turno">${r.variedad}</b></td>
        <td>${tipoBadge}</td>
        <td class="num" style="color:#EA580C;font-weight:600;">${r.proyeccion_kg > 0 ? fmtNum(r.proyeccion_kg, 2) : ''}</td>
        <td class="num">${fmtNum(r.area_ha, 2)}</td>
        <td class="num" style="color:#007AFF;font-weight:600;">${fmtNum(r.ha_real_1ra, 2)}</td>
        <td class="num" style="color:#007AFF;">${fmtNum(r.ha_real_2da, 2)}</td>
        <td class="num" style="color:#15803D;font-weight:600;">${fmtNum(r.ha_aj_1ra, 2)}</td>
        <td class="num" style="color:#15803D;">${fmtNum(r.ha_aj_2da, 2)}</td>
        <td class="num">${r.rend_proy > 0 ? fmtNum(r.rend_proy, 2) : ''}</td>
        <td class="num" style="color:#007AFF;">${r.kgha_real_1ra != null ? fmtNum(r.kgha_real_1ra, 2) : ''}</td>
        <td class="num" style="color:#007AFF;">${r.kgha_real_2da != null ? fmtNum(r.kgha_real_2da, 2) : ''}</td>
        <td class="num">${khAj1}</td>
        <td class="num">${khAj2}</td>
        ${dayCells}
        <td class="num"><b>${fmtNum(totCol, 2)}</b></td>
        <td class="num ${diffCls}">${r.diff_vs_proy_kg > 0 ? '+' : ''}${fmtNum(r.diff_vs_proy_kg, 2)}</td>
        <td style="max-width:260px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;cursor:pointer;" class="btn-diag" data-key="${r.key}" title="${(r.motivo_ajuste || '').replace(/"/g, '&quot;')}">${r.motivo_ajuste || '-'}</td>
      </tr>`;
    })
    .join('');

  tbody.querySelectorAll('.cell-edit').forEach((el) => {
    el.addEventListener('click', () => {
      const row = STATE.detalleData.rows.find((x) => x.key === el.dataset.key);
      if (!row) return;
      openCellModal(row, el.dataset.dia);
    });
  });

  tbody.querySelectorAll('.kgha-editable').forEach((el) => {
    el.addEventListener('click', () => {
      const row = STATE.detalleData.rows.find((x) => x.key === el.dataset.key);
      if (!row) return;
      openKgHaModal(row, parseInt(el.dataset.pas, 10) || 1);
    });
  });

  tbody.querySelectorAll('.btn-diag').forEach((btn) => {
    btn.addEventListener('click', () => {
      const row = STATE.detalleData.rows.find((x) => x.key === btn.dataset.key);
      if (!row) return;
      openDiagModal(row);
    });
  });
}

const DIAS_SEM = ['Lunes', 'Martes', 'Miércoles', 'Jueves', 'Viernes', 'Sábado'];
const FIELDS_SEM = ['lunes', 'martes', 'miercoles', 'jueves', 'viernes', 'sabado'];

function updateCalcKgPreview() {
  const r = parseFloat(document.getElementById('edit-rend-input')?.value) || 0;
  const h = parseFloat(document.getElementById('edit-ha-input')?.value) || 0;
  const el = document.getElementById('edit-calc-kg');
  if (el) el.textContent = `${fmtNum(r * h, 1)} kg`;
}

function updateImplicitRendPreview() {
  if (!STATE.editCtx) return;
  const kg = parseFloat(document.getElementById('edit-kg-input')?.value) || 0;
  const ha = STATE.editCtx.haDisp > 0 ? STATE.editCtx.haDisp : STATE.editCtx.row.area_ha;
  const rend = ha > 0 ? kg / ha : 0;
  const lbl = document.getElementById('edit-implicit-lbl');
  const val = document.getElementById('edit-implicit-val');
  if (lbl) lbl.textContent = `Rendimiento implícito para ${STATE.editCtx.targetDia} (${fmtNum(ha, 2)} ha disponibles)`;
  if (val) val.textContent = `${fmtNum(rend, 1)} kg/ha`;
}

function syncEditModalPasadaFields() {
  const ctx = STATE.editCtx;
  if (!ctx) return;
  const pas = ctx.pasada;
  const kgCur = pas === 2 ? ctx.k2 : ctx.k1;
  const haCur = pas === 2
    ? (ctx.h2 > 0 ? ctx.h2 : (ctx.row.ha_aj_2da > 0 ? ctx.row.ha_aj_2da : ctx.row.area_ha))
    : (ctx.h1 > 0 ? ctx.h1 : (ctx.row.ha_aj_1ra > 0 ? ctx.row.ha_aj_1ra : ctx.row.area_ha));
  const rendCur = haCur > 0 && kgCur > 0
    ? kgCur / haCur
    : (pas === 2 ? (ctx.row.kgha_aj_2da || ctx.row.rend_proy * 0.6 || 0) : (ctx.row.kgha_aj_1ra || ctx.row.rend_ajustado || ctx.row.rend_proy || 0));

  ctx.haDisp = haCur > 0 ? haCur : Math.max(ctx.row.area_ha, 0.01);
  const kgLbl = document.getElementById('edit-kg-label');
  if (kgLbl) kgLbl.textContent = `Kilos para ${pas}ª Pasada (kg)`;
  const clrBtn = document.getElementById('btn-cell-clear-pasada');
  if (clrBtn) clrBtn.textContent = `Eliminar solo ${pas}ª Pasada`;

  document.getElementById('edit-kg-input').value = kgCur > 0 ? kgCur.toFixed(2) : '';
  document.getElementById('edit-rend-input').value = rendCur > 0 ? rendCur.toFixed(1) : '';
  document.getElementById('edit-ha-input').value = ctx.haDisp.toFixed(2);
  updateImplicitRendPreview();
  updateCalcKgPreview();
}

async function openCellModal(row, dia) {
  const idx = DIAS_SEM.indexOf(dia);
  const dIdx = idx >= 0 ? idx : 0;
  const fName = FIELDS_SEM[dIdx];
  const val = Number(row[fName]) || 0;
  const orig = row[`${fName}_origen`] || 'vacio';

  let k1 = Number(row.dias_kg_1ra?.[dIdx]) || 0;
  let h1 = Number(row.dias_ha_1ra?.[dIdx]) || 0;
  let k2 = Number(row.dias_kg_2da?.[dIdx]) || 0;
  let h2 = Number(row.dias_ha_2da?.[dIdx]) || 0;
  if (k1 <= 0 && k2 <= 0 && val > 0) {
    if (orig === 'auto_ciclo') {
      k2 = val;
      h2 = row.ha_aj_2da > 0 ? row.ha_aj_2da : row.area_ha;
    } else {
      k1 = val;
      h1 = row.ha_aj_1ra > 0 ? row.ha_aj_1ra : row.area_ha;
    }
  }
  const r1 = h1 > 0 && k1 > 0 ? k1 / h1 : 0;
  const r2 = h2 > 0 && k2 > 0 ? k2 / h2 : 0;
  const pasInit = (k2 > 0 && k1 <= 0) ? 2 : 1;
  const haDisp = Math.max(pasInit === 2 ? (h2 || row.area_ha) : (h1 || row.ha_aj_1ra || row.area_ha), 0.01);

  STATE.editCtx = { row, origDia: dia, targetDia: dia, orig, haDisp, pasada: pasInit, k1, h1, k2, h2 };
  STATE.editMode = 'kg';

  document.getElementById('edit-cell-title').textContent = `Registrar Cosecha • ${dia}`;
  document.getElementById('edit-cell-sub').textContent =
    `Sector ${row.sector} • Módulo ${row.modulo} • Turno ${row.turno} • ${row.variedad} (${row.tipo}) • ${fmtNum(row.area_ha, 2)} ha`;
  const badge = document.getElementById('edit-cell-badge');
  if (badge) {
    if (orig === 'manual') { badge.className = 'tag tag-purple'; badge.textContent = 'Edición manual'; }
    else if (orig === 'sap') { badge.className = 'tag tag-blue'; badge.textContent = 'Real SAP'; }
    else if (orig === 'auto' || orig === 'auto_ciclo') { badge.className = 'tag tag-amber'; badge.textContent = 'Ajuste automático'; }
    else if (orig === 'ruta') { badge.className = 'tag tag-rose'; badge.textContent = 'Ruta (Sin Kg SAP)'; }
    else { badge.className = 'tag tag-zinc'; badge.textContent = 'Sin asignación'; }
  }

  const infoBox = document.getElementById('edit-cell-info-box');
  const hasBoth = k1 > 0 && k2 > 0;
  const pasCard = (titulo, pillCls, kg, ha, rd) => `
    <div style="background:#FFFFFF;border:1px solid #E2E8F0;border-radius:10px;padding:9px 11px;margin-top:7px;">
      <div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:6px;">
        <span class="tag ${pillCls}" style="font-size:10.5px;">${titulo}</span>
        <span style="font-size:11px;color:#64748B;">${kg > 0 ? 'Asignada' : 'Sin asignación'}</span>
      </div>
      <div style="display:grid;grid-template-columns:repeat(3,1fr);gap:8px;">
        <div><div style="font-size:10.5px;color:#64748B;">Kilos</div><div style="font-size:14px;font-weight:800;color:#0F172A;">${fmtNum(kg, 1)} kg</div></div>
        <div><div style="font-size:10.5px;color:#64748B;">Hectáreas</div><div style="font-size:14px;font-weight:800;color:#0F172A;">${fmtNum(ha, 2)} ha</div></div>
        <div><div style="font-size:10.5px;color:#64748B;">Rendimiento</div><div style="font-size:14px;font-weight:800;color:#0F172A;">${fmtNum(rd, 1)} kg/ha</div></div>
      </div>
    </div>
  `;

  infoBox.innerHTML = `
    <div style="display:flex;justify-content:space-between;align-items:center;">
      <span style="font-size:12.5px;font-weight:700;color:#1E293B;">Desglose del día (${dia})</span>
      ${hasBoth ? `<span class="tag tag-blue" style="font-size:11px;">Total celda: ${fmtNum(k1 + k2, 1)} kg (1ª + 2ª)</span>` : `<span class="tag tag-zinc" style="font-size:10.5px;">${k2 > 0 ? '2ª Pasada' : '1ª Pasada'}</span>`}
    </div>
    ${(hasBoth || row.variedad === 'ROCIO' || k2 > 0)
      ? pasCard('1ª Pasada', 'tag-green', k1, h1, r1) + pasCard('2ª Pasada', 'tag-amber', k2, h2, r2)
      : pasCard('1ª Pasada', 'tag-green', k1, h1 || haDisp, r1)}
    <div style="font-size:11.5px;color:#334155;line-height:1.45;margin:8px 0 4px;"><b>Criterio:</b> ${row.motivo_ajuste || 'Sin criterio registrado'}</div>
    <div style="font-size:11.5px;color:#475569;line-height:1.45;" id="edit-cell-valvulas"><b>Válvulas:</b> Cargando válvulas del turno...</div>
  `;

  document.querySelectorAll('#edit-day-switch [data-edit-dia]').forEach((b) => {
    b.classList.toggle('active', b.dataset.editDia === dia);
  });
  document.querySelectorAll('#edit-pasada-switch [data-edit-pas]').forEach((b) => {
    b.classList.toggle('active', parseInt(b.dataset.editPas, 10) === pasInit);
  });
  document.getElementById('mode-kg-btn').classList.add('active');
  document.getElementById('mode-rend-btn').classList.remove('active');
  document.getElementById('edit-mode-kg').style.display = 'block';
  document.getElementById('edit-mode-rend').style.display = 'none';
  document.getElementById('edit-nota-input').value = '';
  syncEditModalPasadaFields();
  openModal('modal-edit-cell');

  // Cargar válvulas del turno en segundo plano para mostrar el detalle exacto por válvula
  try {
    const f = getFilters();
    const rData = await invoke('get_rutas_view', {
      filters: { ...f, modulo: [row.modulo], turno: [row.turno], variedad: [row.variedad], breeder: [], grupo: [] },
    });
    const valvs = (rData.valvulas || []);
    const elV = document.getElementById('edit-cell-valvulas');
    if (elV) {
      if (valvs.length > 0) {
        const totAreaV = valvs.reduce((a, v) => a + (v.area_ha || 0), 0) || row.area_ha || 1;
        elV.innerHTML = '<b>Válvulas:</b> ' + valvs.map((v) => {
          const kgV = val > 0 ? (val * (v.area_ha / totAreaV)) : (v.kg_sap_total || v.kg_total || 0);
          return `${v.codigo_norm} (${fmtNum(v.area_ha, 2)} ha, ${fmtNum(kgV, 1)} kg)`;
        }).join(' • ');
      } else {
        elV.innerHTML = '<b>Válvulas:</b> Sin detalle de válvulas registrado.';
      }
    }
  } catch { /* silent */ }
}

function openKgHaModal(row, pas) {
  const ha = pas === 2 ? (row.ha_aj_2da > 0 ? row.ha_aj_2da : row.area_ha) : (row.ha_aj_1ra > 0 ? row.ha_aj_1ra : row.area_ha);
  const curRend = pas === 2 ? (row.kgha_aj_2da ?? row.rend_proy ?? 0) : (row.kgha_aj_1ra ?? row.rend_ajustado ?? row.rend_proy ?? 0);
  const origDays = [];
  const origVals = {};
  FIELDS_SEM.forEach((fName, idx) => {
    const v = Number(row[fName]) || 0;
    const o = row[`${fName}_origen`] || 'vacio';
    if (v > 0 && o !== 'sap') {
      origDays.push(DIAS_SEM[idx]);
      origVals[DIAS_SEM[idx]] = v;
    }
  });
  const selectedDays = origDays.length > 0 ? [...origDays] : [document.getElementById('aj-desde')?.value || 'Martes'];
  const totOrig = selectedDays.reduce((a, d) => a + (origVals[d] || 0), 0);
  const pcts = {};
  selectedDays.forEach((d) => {
    pcts[d] = totOrig > 0 ? Math.round(((origVals[d] || 0) / totOrig) * 1000) / 10 : Math.round((100 / selectedDays.length) * 10) / 10;
  });

  STATE.kghaCtx = { row, pas, ha, curRend, origDays, origVals, selectedDays, pcts };

  document.getElementById('kgha-modal-title').textContent = `Ajustar Rendimiento • ${pas}ª Pasada`;
  document.getElementById('kgha-modal-sub').textContent =
    `Sector ${row.sector} • Módulo ${row.modulo} • Turno ${row.turno} • ${row.variedad} (${row.tipo}) • ${fmtNum(row.area_ha, 2)} ha`;
  const hasManual = FIELDS_SEM.some((f) => row[`${f}_origen`] === 'manual');
  const badge = document.getElementById('kgha-modal-badge');
  if (badge) {
    badge.className = hasManual ? 'tag tag-purple' : 'tag tag-amber';
    badge.textContent = hasManual ? 'Edición manual' : 'Ajuste automático';
  }

  document.getElementById('kgha-kpi-cards').innerHTML = `
    <div class="kgha-kpi-card">
      <div class="kgha-kpi-lbl">Área asignada</div>
      <div class="kgha-kpi-val">${fmtNum(ha, 2)} ha</div>
    </div>
    <div class="kgha-kpi-card">
      <div class="kgha-kpi-lbl">Rendimiento actual</div>
      <div class="kgha-kpi-val" style="color:#0284C7;">${fmtNum(curRend, 2)} kg/ha</div>
      <div class="kgha-kpi-sub">Total: ${fmtNum(curRend * ha, 1)} kg</div>
    </div>
    <div class="kgha-kpi-card">
      <div class="kgha-kpi-lbl">Rendimiento proyección</div>
      <div class="kgha-kpi-val" style="color:#16A34A;">${fmtNum(row.rend_proy, 2)} kg/ha</div>
      <div class="kgha-kpi-sub">Total: ${fmtNum(row.proyeccion_kg, 1)} kg</div>
    </div>
  `;
  const linkProy = document.getElementById('kgha-usar-proy-link');
  if (linkProy) linkProy.textContent = `Usar proyección (${fmtNum(row.rend_proy, 2)})`;
  document.getElementById('kgha-modal-input').value = curRend > 0 ? curRend.toFixed(2) : '';
  renderKgHaModalDist();
  openModal('modal-edit-kgha');
}

function renderKgHaModalDist() {
  const ctx = STATE.kghaCtx;
  if (!ctx) return;
  const targetRend = parseFloat(document.getElementById('kgha-modal-input')?.value) || 0;
  const newTotKg = targetRend * ctx.ha;
  const oldTotKg = ctx.curRend * ctx.ha;
  const deltaTot = newTotKg - oldTotKg;
  const pctSum = ctx.selectedDays.reduce((a, d) => a + (Number(ctx.pcts[d]) || 0), 0);

  const badgeSum = document.getElementById('kgha-pct-sum-badge');
  if (badgeSum) {
    badgeSum.textContent = `${pctSum.toFixed(1)}%`;
    badgeSum.className = Math.abs(pctSum - 100) < 0.6 ? 'tag tag-green' : 'tag tag-amber';
  }
  const totEl = document.getElementById('kgha-total-preview');
  if (totEl) {
    const dCls = deltaTot >= 0 ? 'text-pos' : 'text-neg';
    totEl.innerHTML = `Total: ${fmtNum(newTotKg, 2)} kg (<span class="${dCls}">${deltaTot >= 0 ? '+' : ''}${fmtNum(deltaTot, 1)} kg</span>)`;
  }
  const cntEl = document.getElementById('kgha-days-count');
  if (cntEl) cntEl.textContent = `${ctx.selectedDays.length} ${ctx.selectedDays.length === 1 ? 'día seleccionado' : 'días seleccionados'}`;

  const bar = document.getElementById('kgha-days-bar');
  if (bar) {
    bar.innerHTML = DIAS_SEM.map((d) => {
      const act = ctx.selectedDays.includes(d);
      return `<button type="button" class="kgha-day-btn ${act ? 'active' : ''}" data-kgha-day="${d}">${act ? '✓ ' : ''}${d}</button>`;
    }).join('');
    bar.querySelectorAll('[data-kgha-day]').forEach((btn) => {
      btn.addEventListener('click', () => {
        const d = btn.dataset.kghaDay;
        if (ctx.selectedDays.includes(d)) {
          if (ctx.selectedDays.length <= 1) { showToast('Debe haber al menos 1 día asignado'); return; }
          ctx.selectedDays = ctx.selectedDays.filter((x) => x !== d);
          delete ctx.pcts[d];
        } else {
          ctx.selectedDays.push(d);
          ctx.selectedDays.sort((a, b) => DIAS_SEM.indexOf(a) - DIAS_SEM.indexOf(b));
        }
        const eq = Math.round((100 / ctx.selectedDays.length) * 10) / 10;
        ctx.selectedDays.forEach((x, i) => {
          ctx.pcts[x] = i === ctx.selectedDays.length - 1 ? Math.round((100 - eq * (ctx.selectedDays.length - 1)) * 10) / 10 : eq;
        });
        renderKgHaModalDist();
      });
    });
  }

  const rowsEl = document.getElementById('kgha-day-rows');
  if (rowsEl) {
    const divPct = pctSum > 0 ? pctSum : 100;
    rowsEl.innerHTML = ctx.selectedDays.map((d) => {
      const p = Number(ctx.pcts[d]) || 0;
      const oldV = ctx.origVals[d] || 0;
      const newV = newTotKg * (p / divPct);
      const dv = newV - oldV;
      return `<div class="kgha-day-row">
        <div style="display:flex;align-items:center;gap:8px;">
          <b style="min-width:74px;">${d}</b>
          <input type="number" class="kgha-pct-inp" data-pct-day="${d}" value="${p.toFixed(1)}" step="1" min="0" max="100" />
          <span class="muted">%</span>
        </div>
        <div style="display:flex;align-items:center;gap:8px;">
          ${oldV > 0 ? `<span class="muted" style="text-decoration:line-through;">${fmtNum(oldV, 1)} kg</span>` : ''}
          <b>${fmtNum(newV, 2)} kg</b>
          <span class="${dv >= 0 ? 'text-pos' : 'text-neg'}" style="font-size:11.5px;min-width:60px;text-align:right;">${dv >= 0 ? '+' : ''}${fmtNum(dv, 1)} kg</span>
        </div>
      </div>`;
    }).join('');
    rowsEl.querySelectorAll('.kgha-pct-inp').forEach((inp) => {
      inp.addEventListener('input', () => {
        ctx.pcts[inp.dataset.pctDay] = parseFloat(inp.value) || 0;
        renderKgHaModalDist();
      });
    });
  }
}

async function openDiagModal(row) {
  const mot = row.motivo_ajuste || '';
  const esCierreS1Incomp = /cierre\s*s-1\s*incomplet/i.test(mot);
  const esAvanceAlto = row.avance_ha_pct >= 15 || /avance\s*>\s*15%/i.test(mot);
  const flDelta = Math.round(((row.factor_floral || 1) - 1) * 1000) / 10;
  const frDelta = Math.round(((row.factor_frecuencia || 1) - 1) * 1000) / 10;
  const flBadge = esAvanceAlto
    ? `<span class="tag tag-blue">● Avance Real (${fmtPct(row.avance_ha_pct)})</span>`
    : flDelta > 0.5
      ? `<span class="tag tag-green">● Premio Floral</span>`
      : flDelta < -0.5
        ? `<span class="tag tag-rose">● Castigo Floral</span>`
        : `<span class="tag tag-zinc">● Floral Neutro</span>`;
  const diffPct = row.proyeccion_kg > 0 ? ((row.total_ajustado_kg - row.proyeccion_kg) / row.proyeccion_kg) * 100 : 0;
  const frecStd = row.variedad === 'ROCIO' ? '6d' : '7d';

  document.getElementById('diag-title').innerHTML = `
    <span class="tag tag-zinc">Sector ${row.sector}</span>
    <span class="tag tag-zinc">Módulo ${row.modulo}</span>
    <span class="tag tag-zinc">Turno ${row.turno}</span>
    <span class="tag tag-blue"><b>${row.variedad} · ${row.tipo}</b></span>
    <span class="tag tag-green">${fmtNum(row.area_ha, 2)} ha</span>
    <span class="tag tag-amber">Frecuencia ${frecStd}</span>
  `;

  const steps = [];
  if (esCierreS1Incomp) {
    steps.push({
      t: 'Representatividad de Muestra y Cosecha Previa',
      d: `El turno no finalizó al 100% en la semana anterior (S-1). Al iniciar la semana actual se cerraron las válvulas rezagadas, cuyo rendimiento se encuentra inflado por retención en planta. Al no registrarse cosecha fresca suficiente del nuevo ciclo, se descarta el rendimiento de cierre y se utiliza el rendimiento histórico de S-1 con afectación por curva de maduración.`,
    });
  } else if (esAvanceAlto) {
    steps.push({
      t: 'Representatividad de Muestra y Cosecha Previa',
      d: `El turno registró un avance real de ${fmtNum(row.ha_recorrida, 2)} ha (${fmtPct(row.avance_ha_pct)}), superando el umbral del 15% configurado. Se proyectaron los días restantes usando el rendimiento real observado en semana actual.`,
    });
  } else {
    steps.push({
      t: 'Representatividad de Muestra y Cosecha Previa',
      d: `El turno no registró cosecha previa representativa al momento del corte (${fmtNum(row.ha_recorrida, 2)} ha · ${fmtPct(row.avance_ha_pct)}). Se proyectaron los días restantes utilizando el rendimiento histórico de S-1 (${fmtNum(row.rend_s1, 1)} kg/ha) combinado con la curva de maduración.`,
    });
  }

  if (esAvanceAlto) {
    steps.push({
      t: 'Factor Floral y Fenología',
      d: `Como el avance del turno superó el 15% configurado, el rendimiento observado en campo ya incorpora de forma natural cualquier aceleración o retraso fenológico, evitando duplicar factores multiplicadores.`,
    });
  } else {
    steps.push({
      t: flDelta > 0.5
        ? `Premio Floral por Aceleración de Maduración (+${flDelta.toFixed(1)}%)`
        : flDelta < -0.5
          ? `Castigo Floral por Menor Carga (${flDelta.toFixed(1)}%)`
          : `Tendencia Floral Neutra (${flDelta.toFixed(1)}%)`,
      d: flDelta > 0.5
        ? `Los conteos de floración y frutos en planta superaron la tasa teórica histórica, incrementando el rendimiento base en +${flDelta.toFixed(1)}% para capturar el pico fenológico de maduración.`
        : flDelta < -0.5
          ? `Los conteos de floración muestran una contracción respecto a la semana previa, ajustando el rendimiento base a la baja en ${flDelta.toFixed(1)}%.`
          : `La carga floral de origen se mantiene estable respecto a la semana anterior (factor ${(row.factor_floral || 1).toFixed(3)}).`,
    });
    steps.push({
      t: `Ajuste Comparativo por Frecuencia (${frDelta > 0 ? '+' : ''}${frDelta.toFixed(1)}%)`,
      d: `Compara la frecuencia de cosecha de la semana actual (S) frente a la frecuencia real con la que se obtuvo el rendimiento de S-1. Si el turno descansa más días, acumula mayor carga madura (+%); si descansa menos días, ajusta proporcionalmente a la baja (-%).`,
    });
  }

  const techo25 = row.rend_proy * 1.25;
  const superoTecho = row.rend_ajustado > techo25 + 0.2;
  steps.push({
    t: `Evaluación de Destrabe: ${row.alerta_destrabe || 'NORMAL'} (Score ${row.score_destrabe || 0})`,
    d: row.alerta_destrabe === 'AZUL_SOBREPROY'
      ? `Alerta de Sobreproyección activa (Score ${row.score_destrabe}). El motor aplica freno/atenuación para evitar sobreestimar el cierre semanal frente a la proyección oficial (${fmtNum(row.rend_proy, 1)} kg/ha).`
      : `El rendimiento aplicado (${fmtNum(row.rend_ajustado, 1)} kg/ha) ${superoTecho ? 'superó' : 'no requirió activar'} el tope de destrabe sobre la proyección oficial (${fmtNum(row.rend_proy, 1)} kg/ha; techo +25% = ${fmtNum(techo25, 1)} kg/ha).`,
  });
  if (row.variedad === 'ROCIO' || row.ha_aj_2da > 0) {
    steps.push({
      t: 'Segunda Pasada en Variedad de Ciclo Corto',
      d: `Rocío cuenta con rotación rápida de ciclo corto. La superficie cosechada a inicio de semana cumple su intervalo de descanso y se programa para una 2ª pasada hacia el cierre semanal con rendimiento ajustado.`,
    });
  }

  const dayRowsHtml = DIAS_SEM.map((d, idx) => {
    const fName = FIELDS_SEM[idx];
    const kg = Number(row[fName]) || 0;
    const orig = row[`${fName}_origen`] || 'vacio';
    const h1 = Number(row.dias_ha_1ra?.[idx]) || 0;
    const h2 = Number(row.dias_ha_2da?.[idx]) || 0;
    const k2 = Number(row.dias_kg_2da?.[idx]) || 0;
    let estBadge = '<span class="tag tag-zinc">● Sin cosecha</span>';
    let areaTxt = '-';
    let rendTxt = '-';
    let detTxt = '-';
    if (kg > 0) {
      let haDia = h1 + h2;
      if (orig === 'sap') {
        estBadge = '<span class="tag tag-blue">● Real SAP</span>';
        detTxt = esCierreS1Incomp
          ? 'Recepción oficial SAP (Cierre S-1 · Rendimiento con días extra)'
          : 'Recepción oficial SAP';
        if (haDia <= 0) haDia = row.ha_real_1ra > 0 ? row.ha_real_1ra : row.area_ha;
      } else if (orig === 'manual') {
        estBadge = '<span class="tag tag-purple">● Manual</span>';
        detTxt = mot || 'Edición manual del usuario';
        if (haDia <= 0) haDia = row.ha_aj_1ra > 0 ? row.ha_aj_1ra : row.area_ha;
      } else if (orig === 'auto' || orig === 'auto_ciclo') {
        const es2da = orig === 'auto_ciclo' || (k2 > 0 && (Number(row.dias_kg_1ra?.[idx]) || 0) <= 0);
        estBadge = es2da ? '<span class="tag tag-amber">● 2ª Pasada</span>' : '<span class="tag tag-green">● 1ª Pasada</span>';
        detTxt = mot || 'Ajuste automático';
        if (haDia <= 0) haDia = es2da ? (row.ha_aj_2da || row.area_ha) : (row.ha_aj_1ra || row.area_ha);
      }
      areaTxt = haDia > 0 ? `${fmtNum(haDia, 2)} ha` : '-';
      rendTxt = haDia > 0 ? `${fmtNum(kg / haDia, 1)} kg/ha` : '-';
    } else if (orig === 'ruta') {
      estBadge = '<span class="tag tag-rose">● Ruta (Sin Kg)</span>';
      detTxt = 'Programado en ruta sin registro SAP aún';
    }
    return `<tr>
      <td><b>${d}</b></td>
      <td>${estBadge}</td>
      <td class="num">${areaTxt}</td>
      <td class="num"><b>${kg > 0 ? fmtNum(kg, 1) + ' kg' : '-'}</b></td>
      <td class="num">${rendTxt}</td>
      <td style="font-size:11.5px;color:#475569;white-space:normal;max-width:260px;">${detTxt}</td>
    </tr>`;
  }).join('');

  document.getElementById('diag-body').innerHTML = `
    <div class="diag-criterio-box">
      <div>
        <div style="font-size:10.5px;font-weight:700;color:#64748B;text-transform:uppercase;letter-spacing:0.4px;margin-bottom:4px;">Criterio Sintético</div>
        <div style="font-size:13px;font-weight:700;color:#0F172A;">${mot || 'Sin ajuste aplicado aún (solo datos base SAP).'}</div>
      </div>
      ${flBadge}
    </div>

    <div class="diag-kpi-4">
      <div class="diag-kpi-item">
        <div style="font-size:11px;color:#64748B;font-weight:600;">Proyección Oficial</div>
        <div style="font-size:18px;font-weight:800;color:#0F172A;margin:2px 0;">${fmtNum(row.proyeccion_kg)} kg</div>
        <div style="font-size:11px;color:#64748B;">${fmtNum(row.rend_proy, 1)} kg/ha base</div>
      </div>
      <div class="diag-kpi-item">
        <div style="font-size:11px;color:#64748B;font-weight:600;">Cosecha Real SAP</div>
        <div style="font-size:18px;font-weight:800;color:#0F172A;margin:2px 0;">${fmtNum(row.total_sap_kg, 1)} kg</div>
        <div style="font-size:11px;color:#64748B;">${fmtNum(row.ha_recorrida, 2)} ha · ${fmtPct(row.avance_ha_pct)}</div>
      </div>
      <div class="diag-kpi-item">
        <div style="font-size:11px;color:#64748B;font-weight:600;">Ajuste Final Semana</div>
        <div style="font-size:18px;font-weight:800;color:#0F172A;margin:2px 0;">${fmtNum(row.total_ajustado_kg, 1)} kg</div>
        <div class="${row.diff_vs_proy_kg >= 0 ? 'text-pos' : 'text-neg'}" style="font-size:11px;font-weight:700;">${row.diff_vs_proy_kg >= 0 ? '+' : ''}${fmtNum(row.diff_vs_proy_kg, 1)} kg (${diffPct >= 0 ? '+' : ''}${fmtPct(diffPct)})</div>
      </div>
      <div class="diag-kpi-item">
        <div style="font-size:11px;color:#64748B;font-weight:600;">Superficie y Rend.</div>
        <div style="font-size:18px;font-weight:800;color:#0F172A;margin:2px 0;">${fmtNum(row.area_ha, 2)} ha</div>
        <div style="font-size:11px;color:#64748B;">${fmtNum(row.rend_ajustado, 1)} kg/ha aj.</div>
      </div>
    </div>

    <div style="font-size:11px;font-weight:700;color:#64748B;text-transform:uppercase;letter-spacing:0.4px;">Razonamiento y Reglas de Decisión</div>
    <div class="diag-step-list">
      ${steps.map((s, i) => `
        <div class="diag-step">
          <div class="diag-step-num">${i + 1}</div>
          <div>
            <div style="font-size:12.5px;font-weight:700;color:#0F172A;">${s.t}</div>
            <div style="font-size:12px;color:#475569;line-height:1.45;margin-top:2px;">${s.d}</div>
          </div>
        </div>
      `).join('')}
    </div>

    <div style="font-size:11px;font-weight:700;color:#64748B;text-transform:uppercase;letter-spacing:0.4px;margin-bottom:6px;">Desglose por Día de Cosecha</div>
    <div class="table-wrap" style="max-height:240px;">
      <table class="data-table">
        <thead><tr><th>Día</th><th>Estado</th><th class="num">Área</th><th class="num">Kilos</th><th class="num">Rend.</th><th>Detalle</th></tr></thead>
        <tbody>${dayRowsHtml}</tbody>
      </table>
    </div>

    <details style="margin-top:12px;background:#F8FAFC;border:1px solid #E2E8F0;border-radius:10px;padding:8px 12px;">
      <summary style="cursor:pointer;font-size:12px;font-weight:700;color:#334155;display:flex;align-items:center;gap:8px;">
        <span>Válvulas individuales asignadas</span>
        <span class="tag tag-zinc" id="diag-valv-count" style="font-size:10.5px;">Cargando...</span>
      </summary>
      <div id="diag-valv-list" style="margin-top:8px;font-size:11.5px;color:#475569;">Cargando válvulas del turno...</div>
    </details>
  `;
  openModal('modal-diag');

  // Cargar detalle individual de válvulas del turno
  try {
    const f = getFilters();
    const rData = await invoke('get_rutas_view', {
      filters: { ...f, modulo: [row.modulo], turno: [row.turno], variedad: [row.variedad], breeder: [], grupo: [] },
    });
    const valvs = rData.valvulas || [];
    const cnt = document.getElementById('diag-valv-count');
    const lst = document.getElementById('diag-valv-list');
    if (cnt) cnt.textContent = `${valvs.length} ${valvs.length === 1 ? 'válvula' : 'válvulas'}`;
    if (lst) {
      lst.innerHTML = valvs.length === 0
        ? '<span class="muted">Sin válvulas registradas.</span>'
        : `<table class="data-table"><thead><tr><th>Válvula</th><th class="num">Área</th><th>Días Campo</th><th class="num">Ha Prog</th><th class="num">Kg SAP</th><th>Estado</th></tr></thead><tbody>` +
          valvs.map((v) => `<tr><td><b>${v.codigo_norm}</b></td><td class="num">${fmtNum(v.area_ha, 2)} ha</td><td>${v.dias_activos || '-'}</td><td class="num">${fmtNum(v.ha_total, 2)}</td><td class="num" style="color:#007AFF;">${fmtNum(v.kg_sap_total, 1)}</td><td>${estadoConcilBadge(v.estado)}</td></tr>`).join('') +
          `</tbody></table>`;
    }
  } catch { /* silent */ }
}

// =============================================================================
// TAB 2: RESUMEN (EXACTO A app.R: POR VARIEDAD / MÓDULO Y VARIEDAD / PROGRAMA)
// =============================================================================
function renderResumenDiarioTable(tableId, rows, colTitle) {
  const tot = { proy: 0, sap: 0, aj: 0, dias: [0, 0, 0, 0, 0, 0], realDias: [0, 0, 0, 0, 0, 0] };
  rows.forEach((g) => {
    tot.proy += g.proyeccion_kg;
    tot.sap += g.real_sap_kg;
    tot.aj += g.ajustado_kg;
    for (let i = 0; i < 6; i++) {
      tot.dias[i] += g.dias[i] || 0;
      tot.realDias[i] += g.real_dias?.[i] || 0;
    }
  });
  const totDiff = tot.aj - tot.proy;
  const totDeltaRealAj = tot.sap - tot.aj;
  const isComp = STATE.resModo === 'comparativo';

  const fmtDiffCell = (d) => {
    if (Math.abs(d) < 0.5) return `<td class="num muted">-</td>`;
    const cls = d > 0 ? 'text-pos' : 'text-neg';
    return `<td class="num ${cls}">${d > 0 ? '+' : ''}${fmtNum(d)}</td>`;
  };

  const bodyRows = rows
    .map((g) => {
      const rAj = `<tr>
        <td><b>${g.label}</b>${isComp ? ' <span class="muted" style="font-size:10.5px;">(Ajustado)</span>' : ''}</td>
        ${g.dias.map((v) => `<td class="num">${v > 0 ? fmtNum(v) : '-'}</td>`).join('')}
        <td class="num" style="color:#007AFF;font-weight:700;">${g.ajustado_kg > 0 ? fmtNum(g.ajustado_kg) : '-'}</td>
        <td class="num" style="font-weight:600;">${g.proyeccion_kg > 0 ? fmtNum(g.proyeccion_kg) : '-'}</td>
        ${fmtDiffCell(g.diff_kg)}
      </tr>`;
      if (!isComp) return rAj;
      const rd = g.real_dias || [0, 0, 0, 0, 0, 0];
      const rReal = `<tr class="res-row-real">
        <td style="padding-left:24px;">↳ Real SAP</td>
        ${rd.map((v) => `<td class="num">${v > 0 ? fmtNum(v) : '-'}</td>`).join('')}
        <td class="num"><b>${g.real_sap_kg > 0 ? fmtNum(g.real_sap_kg) : '-'}</b></td>
        <td class="num muted">-</td>
        ${fmtDiffCell(g.real_sap_kg - g.proyeccion_kg)}
      </tr>`;
      const rDel = `<tr class="res-row-delta">
        <td style="padding-left:24px;color:#64748B;">↳ Δ (Real − Aj)</td>
        ${rd.map((v, i) => fmtDiffCell(v - (g.dias[i] || 0))).join('')}
        ${fmtDiffCell(g.real_sap_kg - g.ajustado_kg)}
        <td class="num muted">-</td>
        <td class="num muted">${g.ajustado_kg > 0 ? fmtPct(((g.real_sap_kg - g.ajustado_kg) / g.ajustado_kg) * 100) : '-'}</td>
      </tr>`;
      return rAj + rReal + rDel;
    })
    .join('');

  const footerRows = isComp
    ? `<tr class="row-total-resumen">
        <td>Total Ajustado</td>
        ${tot.dias.map((v) => `<td class="num">${fmtNum(v)}</td>`).join('')}
        <td class="num">${fmtNum(tot.aj)}</td>
        <td class="num">${fmtNum(tot.proy)}</td>
        ${fmtDiffCell(totDiff)}
      </tr>
      <tr class="res-row-real" style="font-weight:800;">
        <td>Total Real SAP</td>
        ${tot.realDias.map((v) => `<td class="num">${fmtNum(v)}</td>`).join('')}
        <td class="num">${fmtNum(tot.sap)}</td>
        <td class="num muted">-</td>
        ${fmtDiffCell(tot.sap - tot.proy)}
      </tr>
      <tr class="res-row-delta" style="font-weight:800;">
        <td>Total Δ (Real − Aj)</td>
        ${tot.realDias.map((v, i) => fmtDiffCell(v - tot.dias[i])).join('')}
        ${fmtDiffCell(totDeltaRealAj)}
        <td class="num muted">-</td>
        <td class="num">${tot.aj > 0 ? fmtPct((totDeltaRealAj / tot.aj) * 100) : '-'}</td>
      </tr>`
    : `<tr class="row-total-resumen">
        <td>Total general</td>
        ${tot.dias.map((v) => `<td class="num">${fmtNum(v)}</td>`).join('')}
        <td class="num">${fmtNum(tot.aj)}</td>
        <td class="num">${fmtNum(tot.proy)}</td>
        ${fmtDiffCell(totDiff)}
      </tr>`;

  document.getElementById(tableId).innerHTML = `
    <thead><tr>
      <th>${colTitle}</th>
      <th class="num">Lunes</th><th class="num">Martes</th><th class="num">Miércoles</th>
      <th class="num">Jueves</th><th class="num">Viernes</th><th class="num">Sábado</th>
      <th class="num">Acumulado</th><th class="num">Proyectado</th><th class="num">Diferencia</th>
    </tr></thead>
    <tbody>${bodyRows}${footerRows}</tbody>
  `;
}

function renderProgramaCompTable(tableId, rows) {
  let totP = 0, totR = 0, totA = 0;
  rows.forEach((g) => { totP += g.proyeccion_kg; totR += g.real_sap_kg; totA += g.ajustado_kg; });
  const totD = totA - totP;
  const totC = totP > 0 ? (totA / totP) * 100 : 0;

  document.getElementById(tableId).innerHTML = `
    <thead><tr>
      <th>Programa Comercial</th><th class="num">Proyección Oficial</th>
      <th class="num">Real SAP</th><th class="num">Ajuste / Cierre</th>
      <th class="num">Diferencia (kg)</th><th class="num">Cumplimiento %</th>
    </tr></thead>
    <tbody>
      ${rows.map((g) => `<tr>
        <td><b>${g.label}</b></td>
        <td class="num">${fmtNum(g.proyeccion_kg)}</td>
        <td class="num" style="color:#007AFF;">${fmtNum(g.real_sap_kg)}</td>
        <td class="num"><b>${fmtNum(g.ajustado_kg)}</b></td>
        <td class="num ${g.diff_kg >= 0 ? 'text-pos' : 'text-neg'}">${g.diff_kg > 0 ? '+' : ''}${fmtNum(g.diff_kg)}</td>
        <td class="num">${fmtPct(g.cumplimiento_pct)}</td>
      </tr>`).join('')}
      <tr style="background:#F2F2F7;font-weight:700;">
        <td>TOTAL GENERAL</td>
        <td class="num">${fmtNum(totP)}</td>
        <td class="num" style="color:#007AFF;">${fmtNum(totR)}</td>
        <td class="num">${fmtNum(totA)}</td>
        <td class="num ${totD >= 0 ? 'text-pos' : 'text-neg'}">${totD > 0 ? '+' : ''}${fmtNum(totD)}</td>
        <td class="num">${fmtPct(totC)}</td>
      </tr>
    </tbody>
  `;

  document.getElementById('txt-esc-pesimista').textContent = `${fmtNum(totA * 0.90)} kg`;
  document.getElementById('txt-esc-optimista').textContent = `${fmtNum(totA * 1.10)} kg`;
}

async function loadResumen() {
  const f = getFilters();
  const escId = document.getElementById('sel-escenario-resumen')?.value || '__actual__';
  const reqFilters = STATE.resAlcance === 'toda'
    ? { ...f, breeder: [], grupo: [], modulo: [], turno: [], variedad: [], modo_vista: 'ajustado', escenario_id: escId }
    : { ...f, modo_vista: 'ajustado', escenario_id: escId };
  const data = await invoke('get_resumen_view', { filters: reqFilters });
  STATE.resumenData = data;

  const sub = `Campaña ${f.campana} • Semana ${f.semana} • ${STATE.resAlcance === 'toda' ? 'Semana Completa' : 'Con Filtros Activos'} • ${STATE.resModo === 'comparativo' ? 'Comparar con Real' : 'Solo Ajustado'}`;
  document.getElementById('subtitulo-res-var').textContent = sub;
  document.getElementById('subtitulo-res-mv').textContent = sub;

  renderResumenDiarioTable('tbl-res-variedad', data.por_variedad, 'Variedad');
  renderResumenDiarioTable('tbl-res-modulo', data.por_modulo_variedad || data.por_modulo, 'Módulo · Variedad');
  renderProgramaCompTable('tbl-res-programa', data.por_programa);
  renderResumenDiarioTable('tbl-res-programa-dias', data.por_programa, 'Programa Comercial');

  ['variedad', 'modulo_variedad', 'programa'].forEach((fm) => {
    const el = document.getElementById(`res-forma-${fm}`);
    if (el) el.style.display = STATE.resForma === fm ? 'block' : 'none';
  });
}

// =============================================================================
// TAB 3: COMPARATIVO (AUDITORÍA + PROY OFICIAL + COMPARAR ESCENARIOS)
// =============================================================================
async function loadComparativo() {
  const escId = document.getElementById('comp-escenario')?.value || '__actual__';
  const data = await invoke('get_comparativo_view', {
    filters: getFilters({ escenario_id: escId }),
  });
  STATE.compData = data;
  renderComparativoView();
}

function renderComparativoView() {
  const data = STATE.compData;
  if (!data) return;

  const multiBar = document.getElementById('comp-multi-esc-bar');
  if (multiBar) multiBar.style.display = STATE.compEnfoque === 'vs_escenarios' ? 'block' : 'none';

  const metrica = document.getElementById('comp-metrica').value;
  const rows = data.auditoria || [];
  const ak = data.audit_kpis || { kg_proy_oficial: 0, kg_ajustado: 0, kg_real: 0, diff_real_aj: 0, desvio_pct: 0, precision_pct: 0, num_filas: 0 };

  document.getElementById('comp-kpis').innerHTML = `
    <div class="kpi-card"><div class="kpi-label">Proyección Oficial</div><div class="kpi-value" style="font-size:22px;">${fmtNum(ak.kg_proy_oficial)} kg</div><span class="kpi-badge kpi-badge-orange">${ak.num_filas} registros</span></div>
    <div class="kpi-card"><div class="kpi-label">Escenario Ajustado</div><div class="kpi-value" style="font-size:22px;color:#15803d;">${fmtNum(ak.kg_ajustado)} kg</div><span class="kpi-badge kpi-badge-green">Cierre estimado</span></div>
    <div class="kpi-card"><div class="kpi-label">Real SAP</div><div class="kpi-value" style="font-size:22px;color:#007AFF;">${fmtNum(ak.kg_real)} kg</div><span class="kpi-badge">Ejecutado</span></div>
    <div class="kpi-card"><div class="kpi-label">Desvío (Real − Ajuste)</div><div class="kpi-value ${ak.diff_real_aj >= 0 ? 'text-pos' : 'text-neg'}" style="font-size:22px;">${ak.diff_real_aj > 0 ? '+' : ''}${fmtNum(ak.diff_real_aj)} kg</div></div>
    <div class="kpi-card"><div class="kpi-label">% Desvío / Precisión</div><div class="kpi-value ${ak.desvio_pct >= 0 ? 'text-pos' : 'text-neg'}" style="font-size:22px;">${ak.desvio_pct > 0 ? '+' : ''}${fmtPct(ak.desvio_pct)}</div><span class="kpi-badge kpi-badge-zinc">Precisión: ${fmtPct(ak.precision_pct)}</span></div>
  `;

  // Agrupar por Módulo para el gráfico
  const byMod = {};
  rows.forEach((r) => {
    if (!byMod[r.modulo]) byMod[r.modulo] = { modulo: r.modulo, proy: 0, real: 0, aj: 0, esc: {} };
    byMod[r.modulo].proy += r.kg_proy_oficial;
    byMod[r.modulo].real += r.kg_real;
    byMod[r.modulo].aj += r.kg_ajustado;
    Object.entries(r.escenarios_kg || {}).forEach(([k, v]) => {
      byMod[r.modulo].esc[k] = (byMod[r.modulo].esc[k] || 0) + v;
    });
  });
  const mods = Object.values(byMod).sort((a, b) => (parseInt(a.modulo, 10) || 99) - (parseInt(b.modulo, 10) || 99));
  const labels = mods.map((m) => `M${m.modulo}`);

  if (STATE.compEnfoque === 'vs_escenarios') {
    document.getElementById('comp-chart-title').textContent = 'COMPARATIVA MULTI-ESCENARIO POR MÓDULO';
    const escNames = Object.keys(mods[0]?.esc || {});
    const pal = ['#34C759', '#007AFF', '#FF9500', '#AF52DE', '#EC4899', '#14B8A6'];
    const traces = escNames.map((nm, idx) => ({
      x: labels,
      y: mods.map((m) => m.esc[nm] || 0),
      name: nm,
      type: 'bar',
      marker: { color: pal[idx % pal.length] },
    }));
    traces.push({ x: labels, y: mods.map((m) => m.real), name: 'Real SAP', type: 'scatter', mode: 'lines+markers', line: { color: '#DC2626', width: 2.5 } });
    Plotly.newPlot('chart-comp-sem', traces, {
      barmode: 'group', margin: { t: 20, r: 20, b: 40, l: 65 }, legend: { orientation: 'h', y: 1.12 },
    }, { responsive: true, displayModeBar: false });
  } else {
    document.getElementById('comp-chart-title').textContent =
      STATE.compEnfoque === 'semana_completa' ? 'PROYECCIÓN OFICIAL VS ESCENARIO VS REAL POR MÓDULO' : 'AUDITORÍA ESCENARIO VS REAL POR MÓDULO';
    const traces = [];
    if (metrica === 'kilos') {
      if (STATE.compEnfoque === 'semana_completa') {
        traces.push({ x: labels, y: mods.map((m) => m.proy), name: 'Proy. Oficial', type: 'bar', marker: { color: '#94A3B8' } });
      }
      traces.push({ x: labels, y: mods.map((m) => m.aj), name: 'Ajustado', type: 'bar', marker: { color: '#34C759' } });
      traces.push({ x: labels, y: mods.map((m) => m.real), name: 'Real SAP', type: 'bar', marker: { color: '#007AFF' } });
    } else if (metrica === 'dif_kg') {
      const vals = mods.map((m) => m.real - m.aj);
      traces.push({ x: labels, y: vals, name: 'Δ Kg (Real − Ajuste)', type: 'bar', marker: { color: vals.map((v) => (v >= 0 ? '#16A34A' : '#DC2626')) } });
    } else {
      const vals = mods.map((m) => (m.aj > 0 ? ((m.real - m.aj) / m.aj) * 100 : 0));
      traces.push({ x: labels, y: vals, name: '% Desvío', type: 'bar', marker: { color: vals.map((v) => (v >= 0 ? '#16A34A' : '#DC2626')) } });
    }
    Plotly.newPlot('chart-comp-sem', traces, {
      barmode: 'group', margin: { t: 20, r: 20, b: 40, l: 65 }, legend: { orientation: 'h', y: 1.12 },
    }, { responsive: true, displayModeBar: false });
  }

  document.getElementById('tbl-comp-mod').innerHTML = `
    <thead><tr>
      <th>Turno</th><th>Pasada</th><th class="num">% Térm</th><th class="num">Proy Oficial</th>
      <th class="num">Ajustado</th><th class="num comp-real-col">Real SAP</th>
      <th class="num">Δ (Real − Aj)</th><th class="num">% Desvío</th>
      <th class="num">Rend Aj</th><th class="num">Rend Real</th><th>Motivo</th>
    </tr></thead>
    <tbody>
      ${rows.slice(0, 300).map((r) => `<tr>
        <td><b>${r.turno_label}</b></td>
        <td class="muted">${r.pasada}</td>
        <td class="num">${r.pct_termino != null ? fmtPct(r.pct_termino, 0) : '-'}</td>
        <td class="num">${fmtNum(r.kg_proy_oficial)}</td>
        <td class="num" style="color:#15803d;"><b>${fmtNum(r.kg_ajustado)}</b></td>
        <td class="num comp-real-col">${fmtNum(r.kg_real)}</td>
        <td class="num ${r.diferencia_kg >= 0 ? 'text-pos' : 'text-neg'}">${r.diferencia_kg > 0 ? '+' : ''}${fmtNum(r.diferencia_kg)}</td>
        <td class="num ${(r.pct_desvio || 0) >= 0 ? 'text-pos' : 'text-neg'}">${r.pct_desvio != null ? (r.pct_desvio > 0 ? '+' : '') + fmtPct(r.pct_desvio) : '-'}</td>
        <td class="num">${r.rend_ajustado != null ? fmtNum(r.rend_ajustado, 1) : '-'}</td>
        <td class="num">${r.rend_real != null ? fmtNum(r.rend_real, 1) : '-'}</td>
        <td class="muted" style="max-width:220px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;">${r.motivo_ajuste}</td>
      </tr>`).join('')}
    </tbody>
  `;
}

// =============================================================================
// TAB 4: RENDIMIENTO Y FENOLOGÍA (8 COLS + 4 COLS DONA S-1 + CARDS)
// =============================================================================
async function loadFenologia() {
  const data = await invoke('get_fenologia_view', { filters: getFilters() });
  STATE.fenoData = data;
  renderFenologiaView();
}

function heatColorFrec(val) {
  if (val == null) return { bg: 'transparent', fg: '#94A3B8' };
  if (val <= 4.5) return { bg: '#C2E7C7', fg: '#14532D' };
  if (val <= 6.5) return { bg: '#E3F2C1', fg: '#365314' };
  if (val <= 7.8) return { bg: '#FEF3C7', fg: '#78350F' };
  if (val <= 9.5) return { bg: '#FDBA74', fg: '#7C2D12' };
  return { bg: '#BF6A3B', fg: '#FFFFFF' };
}

function renderFenologiaView() {
  const data = STATE.fenoData;
  if (!data) return;
  const f = getFilters();
  const c = data.cards || {};
  const isKg = STATE.fenoUnit === 'kg';
  const sems = data.serie.map((r) => String(r.semana));
  const semActStr = String(f.semana);
  const showRend = document.getElementById('feno-capa-rend').checked;
  const showFlor = document.getElementById('feno-capa-flor').checked;
  const showFrec = document.getElementById('feno-capa-frec')?.checked ?? false;

  const titEl = document.getElementById('feno-chart-titulo');
  if (titEl) {
    titEl.textContent = isKg ? 'Tendencia Semanal de Cosecha (Kg)' : 'Tendencia Semanal de Rendimiento (Kg/ha)';
  }

  const semDesfase = ((c.floral_dias_mad || 56) / 7).toFixed(1);
  const traces = [];
  const grpSeries = data.series_agrupadas || [];
  // Mostrar múltiples series siempre que el agrupamiento activo produzca >1 grupo (top 25 si hay muchos)
  const isCustomGroup = (STATE.agruparPor || []).length < 6;
  const usarMultiGrupo = showRend && grpSeries.length > 1 && (grpSeries.length <= 25 || isCustomGroup);
  const palGrp = ['#007AFF', '#34C759', '#FF9500', '#AF52DE', '#EC4899', '#14B8A6', '#EF4444', '#6366F1', '#84CC16', '#06B6D4', '#F59E0B', '#8B5CF6', '#10B981', '#F43F5E', '#0EA5E9', '#D97706', '#059669', '#7C3AED', '#DB2777', '#2563EB'];

  if (usarMultiGrupo) {
    const shown = grpSeries.slice(0, 25);
    if (titEl) {
      const dimsLbl = (STATE.agruparPor || []).filter((d) => d !== 'Válvula').join(' · ') || 'Consolidado';
      titEl.textContent = `${isKg ? 'Tendencia Semanal (Kg)' : 'Tendencia Semanal (Kg/ha)'} — Por ${dimsLbl} (${shown.length}${grpSeries.length > 25 ? ` de ${grpSeries.length}` : ''})`;
    }
    shown.forEach((gs, idx) => {
      traces.push({
        x: gs.semanas.map((s) => String(s)),
        y: isKg ? gs.kg : gs.rend,
        name: gs.label,
        type: 'scatter',
        mode: 'lines+markers',
        line: { color: palGrp[idx % palGrp.length], width: 2.1 },
        marker: { size: 5, color: palGrp[idx % palGrp.length] },
      });
    });
  } else if (showRend) {
    traces.push({
      x: sems,
      y: data.serie.map((r) => (r.kg_total > 0 ? (isKg ? r.kg_total : r.rend_kg_ha) : null)),
      name: 'Cosecha Real (SAP)',
      type: 'scatter',
      mode: 'lines+markers',
      line: { color: '#007AFF', width: 2.6 },
      marker: { size: 6, color: '#007AFF' },
      connectgaps: false,
    });

    // Última semana real previa (< sem actual) para anclar las trazas de Ajuste y Proyección con Tam_Marker = 0 (1:1 con app.R líneas 20112-20231)
    const idxAct = data.serie.findIndex((r) => r.semana === f.semana);
    let prevRealRow = null;
    for (let i = (idxAct >= 0 ? idxAct - 1 : data.serie.length - 1); i >= 0; i--) {
      const r = data.serie[i];
      if (r.semana !== f.semana && r.kg_total > 0) {
        prevRealRow = r;
        break;
      }
    }
    const prevRealVal = prevRealRow ? (isKg ? prevRealRow.kg_total : prevRealRow.rend_kg_ha) : null;

    // Trazo 2: Cosecha Ajustada (ancla invisible en S-1 real -> punto cuadrado verde en S actual)
    const rowAj = data.serie.find((r) => r.semana === f.semana && r.rend_ajustado != null && r.rend_ajustado > 0);
    if (rowAj) {
      const ajX = [];
      const ajY = [];
      const ajSz = [];
      if (prevRealRow && prevRealVal != null) {
        ajX.push(String(prevRealRow.semana));
        ajY.push(prevRealVal);
        ajSz.push(0);
      }
      ajX.push(String(rowAj.semana));
      ajY.push(isKg ? (rowAj.area_ha > 0 ? Math.round(rowAj.rend_ajustado * rowAj.area_ha * 10) / 10 : rowAj.kg_total) : rowAj.rend_ajustado);
      ajSz.push(8);
      traces.push({
        x: ajX,
        y: ajY,
        name: 'Cosecha Ajustada',
        type: 'scatter',
        mode: ajX.length > 1 ? 'lines+markers' : 'markers',
        line: { color: '#34C759', dash: 'dash', width: 2.4 },
        marker: { symbol: 'square', size: ajSz, color: '#34C759' },
      });
    }

    // Trazo 3: Proyección Oficial (ancla invisible en S-1 real -> diamantes naranja solo en S actual y S+1)
    const semNext = f.semana >= 52 ? 1 : f.semana + 1;
    const rowProyAct = data.serie.find((r) => r.semana === f.semana && r.rend_proy != null && r.rend_proy > 0);
    const rowProyNext = data.serie.find((r) => r.semana === semNext && r.rend_proy != null && r.rend_proy > 0);
    if (rowProyAct || rowProyNext) {
      const prX = [];
      const prY = [];
      const prSz = [];
      if (prevRealRow && prevRealVal != null) {
        prX.push(String(prevRealRow.semana));
        prY.push(prevRealVal);
        prSz.push(0);
      }
      if (rowProyAct) {
        prX.push(String(rowProyAct.semana));
        prY.push(isKg ? rowProyAct.proyeccion_kg : rowProyAct.rend_proy);
        prSz.push(7);
      }
      if (rowProyNext) {
        prX.push(String(rowProyNext.semana));
        prY.push(isKg ? rowProyNext.proyeccion_kg : rowProyNext.rend_proy);
        prSz.push(7);
      }
      traces.push({
        x: prX,
        y: prY,
        name: 'Proyección Oficial',
        type: 'scatter',
        mode: prX.length > 1 ? 'lines+markers' : 'markers',
        line: { color: '#FF9500', dash: 'dot', width: 2.2 },
        marker: { symbol: 'diamond', size: prSz, color: '#FF9500' },
      });
    }
  }
  if (showFlor) {
    traces.push({
      x: sems,
      y: data.serie.map((r) => (r.carga_floral_pl > 0 ? r.carga_floral_pl : null)),
      name: `Conteo Floral (+${semDesfase} sem)`,
      yaxis: 'y2',
      type: 'scatter',
      mode: 'lines+markers',
      line: { color: '#5856D6', dash: 'dash', width: 2.1 },
      marker: { symbol: 'diamond', size: 6, color: '#5856D6' },
      connectgaps: true,
    });
  }
  if (showFrec) {
    traces.push({
      x: sems,
      y: data.serie.map((r) => r.frecuencia_dias),
      name: 'Frecuencia (días)',
      yaxis: 'y2',
      type: 'scatter',
      mode: 'lines+markers',
      line: { color: '#EA580C', dash: 'dot', width: 2.0 },
      marker: { size: 5, color: '#EA580C' },
      connectgaps: true,
    });
  }

  const shapes = [];
  const annotations = [];
  const xIdxAct = sems.indexOf(semActStr);
  if (xIdxAct >= 0) {
    shapes.push({
      type: 'line', x0: xIdxAct, x1: xIdxAct, y0: 0, y1: 1, yref: 'paper',
      line: { color: '#94A3B8', width: 1.3, dash: 'dash' },
    });
    annotations.push({
      x: xIdxAct, y: 1.03, yref: 'paper', text: `S${f.semana} (Actual)`,
      showarrow: false, font: { size: 11, color: '#334155', weight: 700 },
      bgcolor: '#F1F5F9', bordercolor: '#CBD5E1', borderwidth: 1, borderpad: 4,
    });
  }

  Plotly.newPlot('chart-feno-rend', traces, {
    margin: { t: 36, r: 62, b: 68, l: 64 },
    legend: { orientation: 'h', x: 0.5, xanchor: 'center', y: -0.18, font: { size: 11 } },
    xaxis: {
      title: 'Semana de Cosecha',
      type: 'category',
      categoryorder: 'array',
      categoryarray: sems,
      gridcolor: '#F1F5F9',
    },
    yaxis: { title: isKg ? 'Cosecha (Kg)' : 'Rendimiento (Kg/ha)', gridcolor: '#F1F5F9', rangemode: 'tozero' },
    yaxis2: {
      title: showFrec && !showFlor ? 'Frecuencia (días)' : 'Carga Floral (Órg/Planta)',
      overlaying: 'y', side: 'right', showgrid: false, rangemode: 'tozero',
      titlefont: { color: '#5856D6' }, tickfont: { color: '#5856D6' },
    },
    shapes,
    annotations,
  }, { responsive: true, displayModeBar: false });

  // Matriz Semanal de Frecuencia de Cosecha (Heatmap)
  const hSems = (data.frecuencia_semanas || []).slice(-14);
  const hRows = data.frecuencia_heatmap || [];
  const tblHeat = document.getElementById('tbl-frec-heatmap');
  if (tblHeat) {
    tblHeat.innerHTML = `
      <thead><tr>
        <th>Turno</th>
        ${hSems.map((s) => `<th class="num">S${s}</th>`).join('')}
        <th class="num">Prom</th>
      </tr></thead>
      <tbody>
        ${hRows.length === 0 ? `<tr><td colspan="${hSems.length + 2}" class="muted" style="text-align:center;padding:16px;">Sin historial de frecuencia para los filtros actuales.</td></tr>` :
          hRows.map((hr) => `<tr>
            <td><b>${hr.turno_key}</b></td>
            ${hSems.map((s) => {
              const v = hr.valores?.[s] ?? hr.valores?.[String(s)] ?? null;
              const col = heatColorFrec(v);
              return `<td class="heat-cell" style="background:${col.bg};color:${col.fg};">${v != null ? Number(v).toFixed(1) : '—'}</td>`;
            }).join('')}
            <td class="num"><b>${Number(hr.promedio || 0).toFixed(1)}d</b></td>
          </tr>`).join('')}
      </tbody>
    `;
  }

  // Tarjeta 1: Rendimiento S-1 por Día (1 o 2 donas lado a lado si hubo 2ª pasada)
  const diasFull = ['Lunes', 'Martes', 'Miércoles', 'Jueves', 'Viernes', 'Sábado'];
  const dayColors = ['#EF4444', '#0EA5E9', '#F97316', '#EAB308', '#22C55E', '#A855F7'];
  document.getElementById('feno-dona-titulo').textContent = `Rendimiento S${data.sem_previa} por Día`;
  const subEl = document.getElementById('feno-dona-sub');
  if (subEl) subEl.textContent = c.turno_label || 'Todos los turnos';

  const wrap = document.getElementById('feno-dona-wrap');
  const legEl = document.getElementById('feno-dona-legend');
  const p1Vals = c.s1_p1_dias || data.s1_dias || [0, 0, 0, 0, 0, 0];
  const p2Vals = c.s1_p2_dias || [0, 0, 0, 0, 0, 0];
  const plotDonut = (divId, vals, centerVal) => {
    const lbls = [];
    const vs = [];
    const cols = [];
    vals.forEach((v, idx) => {
      if (v > 0) {
        lbls.push(diasFull[idx]);
        vs.push(v);
        cols.push(dayColors[idx]);
      }
    });
    if (vs.length === 0) {
      document.getElementById(divId).innerHTML = '<div class="muted" style="text-align:center;padding:50px 0;font-size:11.5px;">Sin cosecha</div>';
      return;
    }
    Plotly.newPlot(divId, [{
      labels: lbls, values: vs, type: 'pie', hole: 0.62,
      marker: { colors: cols }, textinfo: 'percent', textposition: 'inside',
      insidetextfont: { color: '#FFFFFF', size: 10, weight: 700 },
      hovertemplate: '%{label}: %{value:,.1f} kg (%{percent})<extra></extra>',
    }], {
      margin: { t: 4, r: 4, b: 4, l: 4 },
      showlegend: false,
      annotations: [{
        text: `<b>${fmtNum(centerVal, 1)}</b><br><span style="font-size:10px;color:#64748B;">Kg/ha</span>`,
        x: 0.5, y: 0.5, showarrow: false, font: { size: 14, color: '#1C1C1E' },
      }],
    }, { responsive: true, displayModeBar: false });
  };

  if (c.s1_has_2da) {
    wrap.innerHTML = `
      <div style="display:grid;grid-template-columns:1fr 1fr;gap:8px;align-items:center;">
        <div>
          <div style="text-align:center;font-size:11.5px;font-weight:700;color:#1D4ED8;margin-bottom:2px;">1ª Pasada</div>
          <div id="chart-feno-dona-p1" style="width:100%;height:155px;"></div>
        </div>
        <div>
          <div style="text-align:center;font-size:11.5px;font-weight:700;color:#EA580C;margin-bottom:2px;">2ª Pasada</div>
          <div id="chart-feno-dona-p2" style="width:100%;height:155px;"></div>
        </div>
      </div>
    `;
    plotDonut('chart-feno-dona-p1', p1Vals, c.s1_p1_rend || 0);
    plotDonut('chart-feno-dona-p2', p2Vals, c.s1_p2_rend || 0);
  } else {
    wrap.innerHTML = '<div id="chart-feno-dona" style="width:100%;height:175px;"></div>';
    plotDonut('chart-feno-dona', p1Vals, c.s1_p1_rend || 0);
  }
  if (legEl) {
    const activeDays = [];
    for (let i = 0; i < 6; i++) {
      if ((p1Vals[i] || 0) > 0 || (p2Vals[i] || 0) > 0) {
        activeDays.push(`<span style="display:inline-flex;align-items:center;gap:4px;"><span style="width:9px;height:9px;border-radius:2px;background:${dayColors[i]};display:inline-block;"></span>${diasFull[i]}</span>`);
      }
    }
    legEl.innerHTML = activeDays.join('');
  }

  // Tarjeta 2: Factor Floral S{sem} (exacta a app.R)
  const impFl = c.floral_impacto_pct ?? 0;
  const pendFl = c.floral_pendiente_pct ?? 0;
  const flBadgeCls = impFl > 0.5 ? 'tag-green' : impFl < -0.5 ? 'tag-rose' : 'tag-zinc';
  const flColor = impFl > 0.5 ? '#16a34a' : impFl < -0.5 ? '#dc2626' : '#334155';
  document.getElementById('feno-card-floral').innerHTML = `
    <div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:8px;">
      <span style="font-size:12.5px;font-weight:700;color:#1C1C1E;"><span class="ek-dot" style="background:#5856D6;"></span>Factor Floral S${f.semana}</span>
      <span class="tag ${flBadgeCls}" style="font-size:10.5px;">${c.floral_tipo_efecto || 'Floral Neutro'}</span>
    </div>
    <div style="display:flex;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:10px;">
      <div>
        <span style="font-size:24px;font-weight:800;color:${flColor};">${impFl > 0 ? '+' : ''}${fmtPct(impFl)}</span>
        <span style="font-size:11.5px;color:#64748B;margin-left:4px;">impacto en cosecha</span>
      </div>
      <span style="font-size:11.5px;color:#64748B;">Pendiente flor: <b style="color:#1C1C1E;">${pendFl > 0 ? '+' : ''}${fmtPct(pendFl)}</b></span>
    </div>
    <div style="display:flex;justify-content:space-between;align-items:center;background:#F8FAFC;border-radius:8px;padding:7px 10px;font-size:11.5px;color:#475569;">
      <span>Origen: <b>Semana ${c.floral_sem_origen || (f.semana - 8)}</b> (hace ${Math.round(c.floral_dias_mad || 56)} días)</span>
      ${c.floral_calibrado ? '<span class="tag tag-blue" style="font-size:10px;">Calibrado</span>' : '<span class="tag tag-zinc" style="font-size:10px;">Estándar</span>'}
    </div>
  `;

  // Tarjeta 3: Rendimiento Aplicado S{sem} (exacta a app.R)
  const rAp = c.rend_aplicado_s ?? 0;
  const rBase = c.rend_base_s1 ?? 0;
  const dVs = c.delta_vs_s1_pct ?? 0;
  const dFrec = c.delta_frec_pct ?? 0;
  const rColor = dVs >= 0 ? '#16a34a' : '#dc2626';
  document.getElementById('feno-card-rend').innerHTML = `
    <div style="display:flex;justify-content:space-between;align-items:center;margin-bottom:8px;">
      <span style="font-size:12.5px;font-weight:700;color:#1C1C1E;"><span class="ek-dot" style="background:#007AFF;"></span>Rendimiento Aplicado S${f.semana}</span>
      <span class="tag tag-zinc" style="font-size:10.5px;">${c.turno_label || 'Todos'}</span>
    </div>
    <div style="display:flex;justify-content:space-between;align-items:baseline;gap:8px;margin-bottom:10px;">
      <div>
        <span style="font-size:24px;font-weight:800;color:${rColor};">${fmtNum(rAp, 1)}</span>
        <span style="font-size:11.5px;color:#64748B;margin-left:3px;">kg/ha (${c.pasada_lbl || '1ª pas'})</span>
      </div>
      <span style="font-size:11.5px;font-weight:700;color:${rColor};">${dVs > 0 ? '+' : ''}${fmtPct(dVs)} vs S${data.sem_previa} 1ª Pas (${fmtNum(rBase, 1)})</span>
    </div>
    <div style="display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:6px;background:#F8FAFC;border-radius:8px;padding:7px 10px;font-size:11px;color:#475569;">
      <span>Base (1ª Pas): <b>${fmtNum(rBase, 1)}</b></span>
      <span>× Flor: <b style="color:${flColor};">${impFl > 0 ? '+' : ''}${fmtPct(impFl)}</b></span>
      <span>× Frec: <b style="color:${dFrec >= 0 ? '#16a34a' : '#dc2626'};">${dFrec > 0 ? '+' : ''}${fmtPct(dFrec)} (${Number(c.frec_s1 || 7).toFixed(1)}d ➔ ${Number(c.frec_s || 7).toFixed(1)}d)</b></span>
    </div>
  `;

  const fls = data.factores_florales || [];
  document.getElementById('tbl-florales').innerHTML = `
    <thead><tr>
      <th>Mód</th><th>Tur</th><th>Variedad</th><th class="num">Días Mad.</th>
      <th>Sem Flor</th><th>Nivel</th><th class="num">Carga Orig</th><th class="num">Carga Ant</th>
      <th class="num">Δ Floral %</th><th class="num">Factor</th><th>Efecto</th>
    </tr></thead>
    <tbody>
      ${fls.map((f) => `<tr>
        <td><b>M${f.modulo}</b></td><td>T${f.turno}</td><td>${f.variedad}</td>
        <td class="num">${fmtNum(f.dias_maduracion)}</td>
        <td>S${f.sem_flor} vs S${f.sem_flor_ant}</td>
        <td>${f.nivel_dato}</td>
        <td class="num">${fmtNum(f.carga_origen, 1)}</td>
        <td class="num">${fmtNum(f.carga_anterior, 1)}</td>
        <td class="num ${f.delta_floral_pct >= 0 ? 'text-pos' : 'text-neg'}">${f.delta_floral_pct > 0 ? '+' : ''}${fmtPct(f.delta_floral_pct)}</td>
        <td class="num"><b>${f.factor_floral.toFixed(3)}</b></td>
        <td><span class="tag ${f.tipo_efecto === 'Premio' ? 'tag-green' : f.tipo_efecto === 'Castigo' ? 'tag-rose' : 'tag-zinc'}">${f.tipo_efecto}</span></td>
      </tr>`).join('')}
    </tbody>
  `;
}

// =============================================================================
// TAB 5: RUTA DE COSECHA (KPIs INLINE + BADGES DIARIOS + MAPA KMZ SATELITAL)
// =============================================================================
function estadoConcilBadge(est) {
  if (est === 'Conciliado OK') return '<span class="tag tag-green">Conciliado OK</span>';
  if (est === 'Ruta sin Kilos SAP') return '<span class="tag tag-amber">Ruta sin Kilos SAP</span>';
  if (est === 'Kilos SAP sin Ruta') return '<span class="tag tag-rose">Kilos SAP sin Ruta</span>';
  if (est === 'Desfase de Día') return '<span class="tag tag-purple">Desfase de Día</span>';
  if (est === 'Cosecha Hoy (D+1)') return '<span class="tag tag-blue">Cosecha Hoy (D+1)</span>';
  return `<span class="tag tag-zinc">${est}</span>`;
}

async function loadRutas() {
  const f = getFilters();
  const mapSem = parseInt(document.getElementById('mapa-semana')?.value || String(f.semana), 10);
  const pasada = document.getElementById('mapa-pasada')?.value || '1';
  const reqF = { ...f, semana: mapSem, modo_vista: STATE.mapVista, pasada };
  const data = await invoke('get_rutas_view', { filters: reqF });
  STATE.rutasData = data;

  // Sumar kg (SAP o programado/ajustado) y ha
  const diasKg = [0, 0, 0, 0, 0, 0];
  const diasHa = [0, 0, 0, 0, 0, 0];
  let kgMapaTot = 0;
  data.valvulas.forEach((v) => {
    kgMapaTot += STATE.mapVista === 'ajustado' ? Math.max(v.kg_sap_total, v.kg_total) : v.kg_sap_total;
    for (let i = 0; i < 6; i++) {
      diasKg[i] += v.kg_dias?.[i] || 0;
      diasHa[i] += v.ha_dias?.[i] || 0;
    }
  });
  const rend = data.ha_programada > 0 ? kgMapaTot / data.ha_programada : 0;
  document.getElementById('mapa-kpi-ha').textContent = `${fmtNum(data.ha_programada, 2)} ha`;
  document.getElementById('mapa-kpi-kg').textContent = `${fmtNum(kgMapaTot)} kg`;
  document.getElementById('mapa-kpi-rend').textContent = `${fmtNum(rend)} kg/ha`;

  const badgeSpecs = [
    ['Lunes', 'rgba(255,0,0,0.1)', '#D32F2F', 'rgba(255,0,0,0.28)'],
    ['Martes', 'rgba(0,162,232,0.12)', '#0288D1', 'rgba(0,162,232,0.3)'],
    ['Miércoles', 'rgba(255,127,39,0.12)', '#E65100', 'rgba(255,127,39,0.3)'],
    ['Jueves', 'rgba(255,235,59,0.22)', '#B45309', 'rgba(251,192,45,0.45)'],
    ['Viernes', 'rgba(0,200,83,0.12)', '#2E7D32', 'rgba(0,200,83,0.3)'],
    ['Sábado', 'rgba(163,73,164,0.12)', '#7B1FA2', 'rgba(163,73,164,0.3)'],
  ];
  document.getElementById('map-avance-diario').innerHTML =
    `<span style="font-weight:700;color:#8E8E93;font-size:11px;margin-right:4px;">Avance Diario:</span>` +
    badgeSpecs.map(([nom, bg, col, brd], idx) =>
      `<span class="legend-pill" style="background:${bg};color:${col};border:1px solid ${brd};">● ${nom}: ${fmtNum(diasHa[idx], 1)} ha (${fmtNum(diasKg[idx])} kg)</span>`
    ).join('');

  const activas = data.valvulas.filter((v) => v.ha_total > 0 || v.kg_sap_total > 0);
  document.getElementById('rutas-valv-count').textContent = `${activas.length} válvulas con actividad de ${data.total_valvulas}`;
  document.getElementById('tbl-rutas').innerHTML = `
    <thead><tr>
      <th>Válvula</th><th>Mód</th><th>Tur</th><th>Variedad</th><th class="num">Área</th>
      <th>Días Campo</th><th class="num">Ha Prog</th><th class="num">Kg Prog</th><th class="num">Kg SAP</th><th>Estado</th>
    </tr></thead>
    <tbody>
      ${(activas.length > 0 ? activas : data.valvulas).slice(0, 300).map((v) => `<tr>
        <td><b>${v.codigo_norm}</b></td><td>M${v.modulo}</td><td>T${v.turno}</td><td>${v.variedad}</td>
        <td class="num">${fmtNum(v.area_ha, 2)}</td>
        <td>${v.dias_activos}</td>
        <td class="num">${fmtNum(v.ha_total, 2)}</td>
        <td class="num">${fmtNum(v.kg_total)}</td>
        <td class="num" style="color:#007AFF;">${fmtNum(v.kg_sap_total)}</td>
        <td>${estadoConcilBadge(v.estado)}</td>
      </tr>`).join('')}
    </tbody>
  `;

  await renderRutasMap(data.valvulas);
}

// Motor Sutherland-Hodgman: divide cada polígono de válvula en 10 franjas de 10% (igual que acp_maplibre.js)
const _RAD_ROT = (62.2 * Math.PI) / 180;
const _COS_R = Math.cos(_RAD_ROT);
const _SIN_R = Math.sin(_RAD_ROT);
const _COS_LAT = Math.cos((-7.026 * Math.PI) / 180);

function _toLocal(pt, lon0, lat0) {
  const dx = (pt[0] - lon0) * _COS_LAT;
  const dy = pt[1] - lat0;
  return [dx * _COS_R - dy * _SIN_R, dx * _SIN_R + dy * _COS_R];
}

function _toGeo(xy, lon0, lat0) {
  const dx = xy[0] * _COS_R + xy[1] * _SIN_R;
  const dy = -xy[0] * _SIN_R + xy[1] * _COS_R;
  return [lon0 + dx / _COS_LAT, lat0 + dy];
}

function _clipHalfPlane(poly, axis, val, keepGreater) {
  if (!poly || poly.length < 3) return [];
  const out = [];
  const inside = (p) => (keepGreater ? p[axis] >= val - 1e-12 : p[axis] <= val + 1e-12);
  for (let i = 0; i < poly.length; i++) {
    const curr = poly[i];
    const prev = poly[(i + poly.length - 1) % poly.length];
    const cIn = inside(curr);
    const pIn = inside(prev);
    if (cIn !== pIn) {
      const denom = curr[axis] - prev[axis];
      const t = Math.abs(denom) > 1e-12 ? (val - prev[axis]) / denom : 0;
      out.push([prev[0] + t * (curr[0] - prev[0]), prev[1] + t * (curr[1] - prev[1])]);
    }
    if (cIn) out.push(curr);
  }
  return out;
}

function buildCells10PctGeojson(gj) {
  const features = [];
  for (let i = 0; i < gj.features.length; i++) {
    const f = gj.features[i];
    if (!f.properties?.es_valvula || !f.geometry || f.geometry.type !== 'Polygon') continue;
    const ring = f.geometry.coordinates[0];
    if (!ring || ring.length < 4) continue;
    const pts = ring.slice(0, ring.length - 1);
    let lon0 = 0, lat0 = 0;
    for (let k = 0; k < pts.length; k++) { lon0 += pts[k][0]; lat0 += pts[k][1]; }
    lon0 /= pts.length; lat0 /= pts.length;

    const localPts = pts.map((p) => _toLocal(p, lon0, lat0));
    let minX = Infinity, maxX = -Infinity, minY = Infinity, maxY = -Infinity;
    for (let k = 0; k < localPts.length; k++) {
      if (localPts[k][0] < minX) minX = localPts[k][0];
      if (localPts[k][0] > maxX) maxX = localPts[k][0];
      if (localPts[k][1] < minY) minY = localPts[k][1];
      if (localPts[k][1] > maxY) maxY = localPts[k][1];
    }
    const axis = (maxX - minX) >= (maxY - minY) ? 0 : 1;
    const vMin = axis === 0 ? minX : minY;
    const vMax = axis === 0 ? maxX : maxY;
    const step = (vMax - vMin) / 10;
    if (step <= 1e-10) continue;

    const cn = String(f.properties.codigo_norm || '').toUpperCase();
    for (let s = 0; s < 10; s++) {
      const a = axis === 0 ? (vMin + s * step) : (vMax - (s + 1) * step);
      const b = axis === 0 ? (vMin + (s + 1) * step) : (vMax - s * step);
      let sub = _clipHalfPlane(localPts, axis, a, true);
      sub = _clipHalfPlane(sub, axis, b, false);
      if (sub.length < 3) continue;
      const geoRing = sub.map((p) => _toGeo(p, lon0, lat0));
      geoRing.push(geoRing[0]);
      features.push({
        type: 'Feature',
        properties: { cn, slot: s, _fill: '#CBD5E1', _op: 0.0 },
        geometry: { type: 'Polygon', coordinates: [geoRing] },
      });
    }
  }
  return { type: 'FeatureCollection', features };
}

function computeValveSlots10(v) {
  const slots = new Array(10).fill(-1);
  if (!v) return slots;
  // Prioridad 1: usar `cells_str` exacto de RUTAS_mapa_cosecha.rds (10 slots separados por coma o pipe)
  if (v.cells_str && String(v.cells_str).trim().length > 0) {
    const dayMap = {
      lunes: 0, lun: 0, '1': 0,
      martes: 1, mar: 1, '2': 1,
      'miércoles': 2, miercoles: 2, mie: 2, '3': 2,
      jueves: 3, jue: 3, '4': 3,
      viernes: 4, vie: 4, '5': 4,
      'sábado': 5, sabado: 5, sab: 5, '6': 5,
    };
    const parts = String(v.cells_str).split(/[,;|]/);
    let anyHit = false;
    for (let i = 0; i < Math.min(10, parts.length); i++) {
      const tok = parts[i].trim().toLowerCase();
      if (tok in dayMap) {
        slots[i] = dayMap[tok];
        anyHit = true;
      }
    }
    if (anyHit) return slots;
  }
  // Prioridad 2: calcular proporcionalmente desde ha_dias / area_ha * 10
  const area = v.area_ha > 0 ? v.area_ha : (v.ha_total > 0 ? v.ha_total : 0);
  if (area <= 0) return slots;
  let cursor = 0;
  for (let d = 0; d < 6 && cursor < 10; d++) {
    const haD = v.ha_dias?.[d] || 0;
    if (haD <= 0) continue;
    let nSlots = Math.round((haD / area) * 10);
    if (nSlots === 0 && haD > 0.001) nSlots = 1;
    for (let k = 0; k < nSlots && cursor < 10; k++) {
      slots[cursor++] = d;
    }
  }
  return slots;
}

async function renderRutasMap(valvulas) {
  if (!STATE.geojsonCache) {
    try {
      const [r1, r2, r3] = await Promise.all([
        fetch('assets/kmz_wgs84.geojson').then((r) => r.json()),
        fetch('assets/kmz_modulos.geojson').then((r) => r.json()).catch(() => null),
        fetch('assets/kmz_modulos_labels.geojson').then((r) => r.json()).catch(() => null),
      ]);
      STATE.geojsonCache = r1;
      STATE.cellsGeoCache = buildCells10PctGeojson(r1);
      STATE.modulosGeoCache = r2;
      STATE.labelsGeoCache = r3;
    } catch (e) {
      showToast(`No se pudo cargar KMZ GeoJSON: ${e}`);
      return;
    }
  }

  const byCode = {};
  const slotsByCode = {};
  valvulas.forEach((v) => {
    const cn = v.codigo_norm.toUpperCase();
    byCode[cn] = v;
    slotsByCode[cn] = computeValveSlots10(v);
  });

  const DAY_COLORS = ['#EF4444', '#0EA5E9', '#F97316', '#EAB308', '#22C55E', '#A855F7'];
  const colorByEstado = (est) => {
    if (est === 'Conciliado OK') return '#22C55E';
    if (est === 'Ruta sin Kilos SAP') return '#F97316';
    if (est === 'Kilos SAP sin Ruta') return '#EF4444';
    if (est === 'Desfase de Día') return '#A855F7';
    if (est === 'Cosecha Hoy (D+1)') return '#0EA5E9';
    return 'rgba(255,255,255,0.22)';
  };
  const usePartialCells = STATE.mapColorMode === 'dia';

  // Actualizar las 10 franjas parciales por válvula
  if (STATE.cellsGeoCache) {
    for (let i = 0; i < STATE.cellsGeoCache.features.length; i++) {
      const cf = STATE.cellsGeoCache.features[i];
      const cn = cf.properties.cn;
      const slots = slotsByCode[cn];
      if (usePartialCells && slots && slots[cf.properties.slot] >= 0) {
        cf.properties._fill = DAY_COLORS[slots[cf.properties.slot]];
        cf.properties._op = 0.84;
      } else {
        cf.properties._fill = '#CBD5E1';
        cf.properties._op = 0.0;
      }
    }
  }

  let minLng = Infinity, minLat = Infinity, maxLng = -Infinity, maxLat = -Infinity;
  const hasFilter = !!(
    document.getElementById('f-breeder').value ||
    document.getElementById('f-grupo').value ||
    document.getElementById('f-modulo').value ||
    document.getElementById('f-turno').value ||
    document.getElementById('f-variedad').value
  );

  const fc = {
    type: 'FeatureCollection',
    features: STATE.geojsonCache.features.map((ft) => {
      const p = ft.properties || {};
      const cn = String(p.codigo_norm || '').toUpperCase();
      const hit = byCode[cn];
      const isValv = !!p.es_valvula;

      let fillCol = 'rgba(148,163,184,0.20)';
      let opacity = 0.20;
      if (isValv) {
        if (hit) {
          if (usePartialCells) {
            // Fondo translúcido para ver la parte NO cosechada; las franjas 10% pintan el avance parcial
            const hasSlots = slotsByCode[cn]?.some((d) => d >= 0);
            fillCol = hasSlots ? 'rgba(255,255,255,0.25)' : (hit.kg_sap_total > 0 ? '#0EA5E9' : 'rgba(255,255,255,0.16)');
            opacity = hasSlots ? 0.16 : (hit.kg_sap_total > 0 ? 0.78 : 0.18);
          } else {
            fillCol = colorByEstado(hit.estado);
            opacity = (hit.ha_total > 0 || hit.kg_sap_total > 0) ? 0.82 : 0.26;
          }
          if (hasFilter && ft.geometry) {
            const ring = ft.geometry.type === 'Polygon'
              ? ft.geometry.coordinates[0]
              : ft.geometry.type === 'MultiPolygon' ? ft.geometry.coordinates[0][0] : null;
            if (ring) {
              for (const pt of ring) {
                if (pt[0] < minLng) minLng = pt[0];
                if (pt[0] > maxLng) maxLng = pt[0];
                if (pt[1] < minLat) minLat = pt[1];
                if (pt[1] > maxLat) maxLat = pt[1];
              }
            }
          }
        } else {
          fillCol = 'rgba(255,255,255,0.12)';
          opacity = hasFilter ? 0.10 : 0.18;
        }
      }

      const pctAv = hit && hit.area_ha > 0 ? Math.min(100, (hit.ha_total / hit.area_ha) * 100) : 0;
      return {
        ...ft,
        properties: {
          ...p,
          _color: fillCol,
          _opacity: opacity,
          _estado: hit ? hit.estado : 'Sin Actividad',
          _sap: hit ? hit.kg_sap_total : 0,
          _ha: hit ? hit.ha_total : 0,
          _area: hit ? hit.area_ha : (p.Area_Ha || 0),
          _pct: pctAv,
          _dias: hit ? hit.dias_activos : '-',
        },
      };
    }),
  };

  if (!STATE.mapInstance) {
    const sources = {
      esri: {
        type: 'raster',
        tiles: ['https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}'],
        tileSize: 256,
        attribution: 'Esri World Imagery',
      },
      valvs: { type: 'geojson', data: fc },
      valvs_cells: { type: 'geojson', data: STATE.cellsGeoCache || { type: 'FeatureCollection', features: [] } },
    };
    const layers = [
      { id: 'bg-solid', type: 'background', paint: { 'background-color': '#F2F2F7' } },
      {
        id: 'bg-raster',
        type: 'raster',
        source: 'esri',
        layout: { visibility: STATE.mapSatVisible ? 'visible' : 'none' },
      },
      {
        id: 'valvs-fill',
        type: 'fill',
        source: 'valvs',
        paint: {
          'fill-color': ['get', '_color'],
          'fill-opacity': ['get', '_opacity'],
        },
      },
      {
        id: 'valvs-cells-fill',
        type: 'fill',
        source: 'valvs_cells',
        paint: {
          'fill-color': ['get', '_fill'],
          'fill-opacity': ['get', '_op'],
        },
      },
      {
        id: 'valvs-line',
        type: 'line',
        source: 'valvs',
        paint: { 'line-color': 'rgba(15,23,42,0.58)', 'line-width': 0.75 },
      },
    ];

    if (STATE.modulosGeoCache) {
      sources.modulos = { type: 'geojson', data: STATE.modulosGeoCache };
      layers.push({
        id: 'modulos-line',
        type: 'line',
        source: 'modulos',
        paint: { 'line-color': '#FFFFFF', 'line-width': 1.8, 'line-opacity': 0.85 },
      });
    }

    STATE.mapInstance = new maplibregl.Map({
      container: 'map-rutas',
      style: { version: 8, sources, layers },
      center: [-79.559, -7.026],
      zoom: 12.6,
      bearing: 57,
    });
    STATE.mapInstance.addControl(new maplibregl.NavigationControl(), 'top-right');

    if (STATE.labelsGeoCache?.features) {
      STATE.labelsGeoCache.features.forEach((ft) => {
        const coords = ft.geometry?.coordinates;
        const lbl = ft.properties?.label;
        if (!coords || !lbl) return;
        const el = document.createElement('div');
        el.style.cssText =
          'background:rgba(15,23,42,0.78);color:#fff;font-size:10.5px;font-weight:700;padding:2px 6px;border-radius:6px;pointer-events:none;border:1px solid rgba(255,255,255,0.35);';
        el.textContent = lbl;
        const mk = new maplibregl.Marker({ element: el }).setLngLat(coords).addTo(STATE.mapInstance);
        STATE.mapMarkers.push(mk);
      });
    }

    STATE.mapInstance.on('click', 'valvs-fill', (e) => {
      const p = e.features?.[0]?.properties;
      if (!p) return;
      new maplibregl.Popup()
        .setLngLat(e.lngLat)
        .setHTML(
          `<div style="font-size:12px;line-height:1.45;">
            <b>${p.codigo_norm || 'Polígono'}</b> ${p.Variedad ? `· ${p.Variedad}` : ''}<br/>
            <b>Avance:</b> ${fmtNum(p._ha, 2)} / ${fmtNum(p._area, 2)} ha (${fmtPct(p._pct, 0)})<br/>
            <b>Estado:</b> ${p._estado}<br/>
            <b>Ruta Campo:</b> ${p._dias}<br/>
            <b>SAP:</b> ${fmtNum(p._sap)} kg
          </div>`
        )
        .addTo(STATE.mapInstance);
    });
    STATE.mapInstance.on('mouseenter', 'valvs-fill', () => {
      STATE.mapInstance.getCanvas().style.cursor = 'pointer';
    });
    STATE.mapInstance.on('mouseleave', 'valvs-fill', () => {
      STATE.mapInstance.getCanvas().style.cursor = '';
    });
  } else {
    STATE.mapInstance.getSource('valvs')?.setData(fc);
    if (STATE.cellsGeoCache) {
      STATE.mapInstance.getSource('valvs_cells')?.setData(STATE.cellsGeoCache);
    }
    if (STATE.mapInstance.getLayer('bg-raster')) {
      STATE.mapInstance.setLayoutProperty(
        'bg-raster',
        'visibility',
        STATE.mapSatVisible ? 'visible' : 'none'
      );
    }
    if (hasFilter && minLng < Infinity) {
      STATE.mapInstance.fitBounds([[minLng, minLat], [maxLng, maxLat]], {
        padding: 46,
        bearing: 57,
        maxZoom: 15.2,
        duration: 250,
      });
    } else {
      STATE.mapInstance.easeTo({ center: [-79.559, -7.026], zoom: 12.6, bearing: 57, duration: 250 });
    }
  }

  setTimeout(() => STATE.mapInstance?.resize(), 120);
}

// =============================================================================
// TAB 6: CONCILIACIÓN (REGLA D+1 + 6 KPIs + PILLS + HOMOLOGADOS)
// =============================================================================
async function loadConciliacion() {
  const data = await invoke('get_conciliacion_view', { filters: getFilters() });
  STATE.concilData = data;
  const k = data.kpis;
  const hom = data.homologados || [];
  const semSel = getFilters().semana;
  const semAct = STATE.bootstrap?.default_semana || semSel;

  const banner = document.getElementById('concil-banner-d1');
  if (semSel === semAct) {
    banner.innerHTML = `<div style="background:rgba(0,122,255,0.08);border:1px solid rgba(0,122,255,0.2);border-radius:10px;padding:9px 13px;font-size:12px;color:#004085;"><b>Semana en Curso (S${semAct}):</b> Las válvulas cosechadas hoy en campo se encuentran en proceso natural en packing y sus kilos se reportarán mañana (ciclo D+1). Por regla operativa, no se marcan como error.</div>`;
  } else if (semSel < semAct) {
    banner.innerHTML = `<div style="background:rgba(52,199,89,0.08);border:1px solid rgba(52,199,89,0.2);border-radius:10px;padding:9px 13px;font-size:12px;color:#155724;"><b>Semana Cerrada (S${semSel}):</b> Todos los turnos y balanzas de packing ya concluyeron su reporte. Cualquier ruta sin kilos o desfase es una discrepancia definitiva a conciliar.</div>`;
  } else {
    banner.innerHTML = `<div style="background:rgba(255,149,0,0.08);border:1px solid rgba(255,149,0,0.2);border-radius:10px;padding:9px 13px;font-size:12px;color:#856404;"><b>Semana Futura (S${semSel}):</b> Datos de proyección y programación estimada.</div>`;
  }

  document.getElementById('concil-kpis').innerHTML = `
    <div class="kpi-card"><div class="kpi-label">Conciliadas OK</div><div class="kpi-value" style="font-size:22px;color:#15803d;">${k.conciliado_ok}</div><span class="kpi-badge kpi-badge-green">${k.total > 0 ? fmtPct((k.conciliado_ok / k.total) * 100) : '0%'}</span></div>
    <div class="kpi-card"><div class="kpi-label">Ruta sin SAP</div><div class="kpi-value" style="font-size:22px;color:#c2410c;">${k.ruta_sin_sap}</div><span class="kpi-badge kpi-badge-orange">${fmtNum(k.ha_sin_sap, 1)} ha</span></div>
    <div class="kpi-card"><div class="kpi-label">SAP sin Ruta</div><div class="kpi-value" style="font-size:22px;color:#be123c;">${k.sap_sin_ruta}</div><span class="kpi-badge kpi-badge-rose">${fmtNum(k.kg_sin_ruta)} kg</span></div>
    <div class="kpi-card"><div class="kpi-label">Desfase de Día</div><div class="kpi-value" style="font-size:22px;color:#7e22ce;">${k.desfase_dia}</div><span class="kpi-badge kpi-badge-purple">Campo vs SAP</span></div>
    <div class="kpi-card"><div class="kpi-label">Cosecha Hoy (D+1)</div><div class="kpi-value" style="font-size:22px;color:#007AFF;">${k.en_proceso_d1}</div><span class="kpi-badge">${fmtNum(k.ha_en_proceso, 1)} ha</span></div>
    <div class="kpi-card"><div class="kpi-label">Homologados SAP</div><div class="kpi-value" style="font-size:22px;color:#D97706;">${hom.length}</div><span class="kpi-badge kpi-badge-orange">SAP → Mapa</span></div>
  `;

  document.getElementById('badge-homologados').textContent = `${hom.length} registros`;
  document.getElementById('tbl-homologados').innerHTML = `
    <thead><tr>
      <th>Cód. SAP Orig.</th><th>Cód. Mapa</th><th>Mód</th><th>Tur SAP → Mapa</th>
      <th>Válvula</th><th>Variedad</th><th class="num">Kg Homologados</th><th>Días SAP</th><th>Motivo</th>
    </tr></thead>
    <tbody>
      ${hom.length === 0 ? '<tr><td colspan="9" class="muted" style="text-align:center;padding:16px;">Sin válvulas homologadas en esta semana.</td></tr>' :
        hom.map((h) => `<tr>
          <td><b>${h.Codigo_SAP_Original || ''}</b></td>
          <td><span class="tag tag-amber">${h.Codigo_Mapa || ''}</span></td>
          <td>M${h.Módulo || h.Modulo || ''}</td>
          <td>T${h.Turno_SAP || ''} → T${h.Turno_Mapa || ''}</td>
          <td>${h.Valvula || ''}</td>
          <td>${h.Variedad || ''}</td>
          <td class="num">${fmtNum(h.Kg_Homologados)}</td>
          <td>${h.Dias_SAP || ''}</td>
          <td class="muted">${h.Motivo || ''}</td>
        </tr>`).join('')}
    </tbody>
  `;
  renderConcilTable();
}

function renderConcilTable() {
  if (!STATE.concilData) return;
  const f = STATE.concilFiltro;
  const rows = STATE.concilData.rows.filter((r) => {
    if (f === 'todas') return true;
    if (f === 'inconsistencias') return r.estado !== 'Conciliado OK' && r.estado !== 'Cosecha Hoy (D+1)';
    return r.estado === f;
  });
  document.getElementById('concil-count-lbl').textContent = `${rows.length} válvulas mostradas`;
  document.getElementById('tbl-concil').innerHTML = `
    <thead><tr>
      <th>Válvula</th><th>Mód</th><th>Tur</th><th>Variedad</th><th class="num">Área</th>
      <th class="num">Ha Campo</th><th class="num">Kg SAP</th><th>Detalle Campo</th><th>Detalle SAP</th><th>Estado</th>
    </tr></thead>
    <tbody>
      ${rows.map((r) => `<tr>
        <td><b>${r.codigo_norm}</b></td><td>M${r.modulo}</td><td>T${r.turno}</td><td>${r.variedad}</td>
        <td class="num">${fmtNum(r.area_ha, 2)}</td>
        <td class="num">${fmtNum(r.ha_total_rc, 2)}</td>
        <td class="num">${fmtNum(r.kg_total_sap)}</td>
        <td>${r.detalle_campo}</td><td>${r.detalle_sap}</td>
        <td>${estadoConcilBadge(r.estado)}</td>
      </tr>`).join('')}
    </tbody>
  `;
}

// =============================================================================
// TAB 7: ALERTAS DE DESTRABE (KPIs + 2 GRÁFICOS PLOTLY + TABLA)
// =============================================================================
async function loadDestrabe() {
  const f = getFilters();
  const data = await invoke('get_destrabe_view', { filters: f });
  STATE.destrabeData = data;
  const k = data.kpis;
  document.getElementById('destrabe-kpis').innerHTML = `
    <div class="kpi-card"><div class="kpi-label">Roja — Destrabe Nuevo</div><div class="kpi-value" style="color:#be123c;">${k.roja_nuevo}</div><span class="kpi-badge kpi-badge-rose">Techo +60%</span></div>
    <div class="kpi-card"><div class="kpi-label">Roja — Cola</div><div class="kpi-value" style="color:#7e22ce;">${k.roja_cola}</div><span class="kpi-badge kpi-badge-purple">Tope +35%</span></div>
    <div class="kpi-card"><div class="kpi-label">Ámbar (Vigilancia)</div><div class="kpi-value" style="color:#c2410c;">${k.ambar}</div><span class="kpi-badge kpi-badge-orange">Techo +40%</span></div>
    <div class="kpi-card"><div class="kpi-label">Sobreproyección</div><div class="kpi-value" style="color:#007AFF;">${k.sobreproy}</div><span class="kpi-badge">Freno <= S-1</span></div>
    <div class="kpi-card"><div class="kpi-label">Kg Proy en Alerta</div><div class="kpi-value">${fmtNum(k.kg_proy_en_alerta)}</div><span class="kpi-badge kpi-badge-zinc">${k.total_turnos} turnos</span></div>
  `;

  const selT = document.getElementById('f-dest-turno');
  const rowsAll = data.rows || [];
  const singleByGlobal = (f.modulo.length === 1 && f.turno.length === 1) || rowsAll.length === 1;
  if (selT) {
    const prev = selT.value;
    selT.innerHTML = '<option value="">— Selecciona 1 turno (bloqueado) —</option>';
    rowsAll.forEach((r) => {
      const opt = document.createElement('option');
      opt.value = r.turno_key;
      opt.textContent = `${r.turno_key} [${r.subtipo_alerta} • ${r.score_efectivo}]`;
      selT.appendChild(opt);
    });
    if (singleByGlobal && rowsAll.length >= 1) {
      selT.value = rowsAll.some((r) => r.turno_key === prev) ? prev : rowsAll[0].turno_key;
    } else if (prev && rowsAll.some((r) => r.turno_key === prev)) {
      selT.value = prev;
    } else {
      selT.value = '';
    }
  }

  const unlocked = Boolean(selT && selT.value);
  renderDestrabeTable();
  renderDestrabeRanking();
  renderDestrabeDiagCharts(unlocked ? data.diagnostico : null);
}

function renderDestrabeDiagCharts(diag) {
  const g3Lock = document.getElementById('dest-g3-lock');
  const g4Lock = document.getElementById('dest-g4-lock');
  const g3Plot = document.getElementById('plot-destrabe-evol');
  const g4Wrap = document.getElementById('dest-g4-charts');
  const t3 = document.getElementById('titulo-dest-g3');
  const t4 = document.getElementById('titulo-dest-g4');

  if (!diag || !diag.turno_key) {
    if (g3Lock) g3Lock.style.display = 'flex';
    if (g4Lock) g4Lock.style.display = 'flex';
    if (g3Plot) g3Plot.style.display = 'none';
    if (g4Wrap) g4Wrap.style.display = 'none';
    if (t3) t3.textContent = '3. Conteo de Fruta vs Cosecha (Por Turno)';
    if (t4) t4.textContent = '4. Maduración & Re-Forecast (Por Turno)';
    return;
  }

  if (g3Lock) g3Lock.style.display = 'none';
  if (g4Lock) g4Lock.style.display = 'none';
  if (g3Plot) g3Plot.style.display = 'block';
  if (g4Wrap) g4Wrap.style.display = 'block';
  if (t3) t3.textContent = `3. Conteo de Fruta vs Cosecha — ${diag.turno_key}`;
  if (t4) t4.textContent = `4. Maduración & Re-Forecast — ${diag.turno_key}`;

  const ev = diag.evolucion || [];
  const sems = ev.map((x) => `S${x.semana}`);
  const y1Max = Math.max(50, ...ev.map((x) => ((x.fase1 || 0) + (x.fase2 || 0) + (x.crema_mad || 0)) * 1.18));
  const y2Max = Math.max(1000, ...ev.map((x) => Math.max(x.kg_proy || 0, x.kg_real || 0) * 1.18));
  Plotly.newPlot('plot-destrabe-evol', [
    { x: sems, y: ev.map((x) => x.fase1), name: 'Fase 1 (pl)', type: 'bar', marker: { color: '#93C5FD' } },
    { x: sems, y: ev.map((x) => x.fase2), name: 'Fase 2 (pl)', type: 'bar', marker: { color: '#60A5FA' } },
    { x: sems, y: ev.map((x) => x.crema_mad), name: 'Crema+Madura (pl)', type: 'bar', marker: { color: '#2563EB' } },
    {
      x: sems,
      y: ev.map((x) => (x.kg_proy > 0 ? x.kg_proy : null)),
      name: 'Kg Proy', yaxis: 'y2', type: 'scatter', mode: 'lines+markers',
      line: { color: '#F59E0B', dash: 'dot', width: 2 },
      marker: { color: '#F59E0B', size: 6 },
      connectgaps: false,
    },
    {
      x: sems,
      y: ev.map((x) => (x.kg_real > 0 ? x.kg_real : null)),
      name: 'Kg Real', yaxis: 'y2', type: 'scatter', mode: 'lines+markers',
      line: { color: '#DC2626', width: 2.5 },
      marker: { color: '#DC2626', size: 7 },
      connectgaps: false,
    },
  ], {
    barmode: 'stack',
    margin: { t: 44, r: 62, b: 50, l: 55 },
    xaxis: { title: `Semana — ${diag.turno_key}`, type: 'category' },
    yaxis: { title: 'Bayas/planta (Conteo S-2)', range: [0, y1Max], gridcolor: '#F1F5F9' },
    yaxis2: { title: 'Kilos (Real vs Proy)', range: [0, y2Max], overlaying: 'y', side: 'right', showgrid: false },
    legend: { orientation: 'h', y: 1.15, x: 0, font: { size: 10 } },
  }, { responsive: true, displayModeBar: false });

  // Chart 4A: Curva de Maduración (días) + Temperatura F7/F9 (1:1 con app.R líneas 25893-25970)
  const madAll = diag.maduracion || [];
  const keyF = STATE.destFase === 'VERDE' ? 'verde' : STATE.destFase === 'FASE1' ? 'fase1' : 'verde_f1';
  const mad = STATE.destFase === 'TODAS' ? madAll : madAll.filter((x) => x[keyF] != null);
  const xMad = mad.map((x) => `S${x.trial_start_week}`);
  const tValsOk = mad.map((x) => x.temp_prom).filter((v) => v != null && Number.isFinite(v));
  const tRange = tValsOk.length >= 2
    ? [Math.floor(Math.min(...tValsOk) - 1), Math.ceil(Math.max(...tValsOk) + 1)]
    : [20, 28];

  const madTraces = [];
  let yTitleMad = `Días (M${diag.modulo})`;
  let diasMax = 15;
  const madShapes = [];

  if (STATE.destFase === 'TODAS') {
    const allVals = mad.flatMap((x) => [x.verde, x.fase1, x.verde_f1]).filter((v) => v != null);
    diasMax = Math.max(15, ...(allVals.map((v) => v * 1.25)));
    madTraces.push({
      x: xMad, y: mad.map((x) => x.verde), name: 'Verde', type: 'scatter', mode: 'lines+markers',
      line: { color: '#16A34A', width: 2 }, marker: { color: '#16A34A', size: 5 },
    });
    madTraces.push({
      x: xMad, y: mad.map((x) => x.fase1), name: 'Fase 1', type: 'scatter', mode: 'lines+markers',
      line: { color: '#2563EB', width: 2 }, marker: { color: '#2563EB', size: 5 },
    });
    madTraces.push({
      x: xMad, y: mad.map((x) => x.verde_f1), name: 'Verde + F1', type: 'scatter', mode: 'lines+markers+text',
      text: mad.map((x) => (x.verde_f1 != null ? `${Number(x.verde_f1).toFixed(1)}d` : '')),
      textposition: 'top center', textfont: { size: 8.5, color: '#581C87' }, cliponaxis: false,
      line: { color: '#7E22CE', width: 2.2 }, marker: { color: '#7E22CE', size: 6 },
    });
  } else {
    const lblY = STATE.destFase === 'VERDE'
      ? `Días VERDE (M${diag.modulo})`
      : STATE.destFase === 'FASE1'
        ? `Días FASE 1 (M${diag.modulo})`
        : `Días VERDE+F1 (M${diag.modulo})`;
    const colF = STATE.destFase === 'VERDE' ? '#16A34A' : STATE.destFase === 'FASE1' ? '#2563EB' : '#7E22CE';
    const umbral = STATE.destFase === 'VERDE' ? 10 : STATE.destFase === 'FASE1' ? 12 : 22;
    const vals = mad.map((x) => x[keyF]);
    yTitleMad = lblY;
    diasMax = Math.max(umbral + 4, ...vals.filter((v) => v != null).map((v) => v * 1.32));
    madTraces.push({
      x: xMad, y: vals, name: lblY, type: 'scatter', mode: 'lines+markers+text',
      text: vals.map((v) => (v != null ? `${Number(v).toFixed(1)}d` : '')),
      textposition: 'top center', textfont: { size: 9, color: colF }, cliponaxis: false,
      line: { color: colF, width: 2.5 }, marker: { color: colF, size: 6 },
    });
    if (mad.length >= 2) {
      madShapes.push({
        type: 'line', x0: 0, x1: mad.length - 1, y0: umbral, y1: umbral,
        line: { color: '#DC2626', dash: 'dash', width: 1 },
      });
    }
  }
  if (tValsOk.length >= 2) {
    madTraces.push({
      x: xMad, y: mad.map((x) => x.temp_prom), name: `T° Prom (${diag.zona_clima})`, yaxis: 'y2',
      type: 'scatter', mode: 'lines+markers',
      line: { color: '#EA580C', dash: 'dot', width: 2.2 },
      marker: { color: '#EA580C', size: 6, symbol: 'diamond' },
    });
  }
  Plotly.newPlot('plot-destrabe-mad', madTraces, {
    margin: { t: 34, r: 56, b: 28, l: 58 },
    xaxis: { title: '', type: 'category' },
    yaxis: { title: yTitleMad, range: [0, diasMax], gridcolor: '#F1F5F9' },
    yaxis2: {
      title: `T° (${diag.zona_clima})`, overlaying: 'y', side: 'right',
      range: tRange, showgrid: false,
      titlefont: { color: '#EA580C', size: 10.5 },
      tickfont: { color: '#EA580C', size: 9.5 },
    },
    shapes: madShapes,
    legend: { orientation: 'h', y: 1.22, x: 0, font: { size: 9.5 } },
  }, { responsive: true, displayModeBar: false });

  // Chart 4B: Comparativo Re-Forecast (4 barras, 1:1 con app.R líneas 25980-26003)
  const rf = diag.reforecast || [0, 0, 0, 0];
  const kgBarMax = Math.max(1000, ...rf.map((v) => (v || 0) * 1.32));
  Plotly.newPlot('plot-destrabe-ref', [{
    x: ['Real S-1', 'Proy Oficial (S-2)', 'Re-Forecast (S-1)', 'Real Actual S'],
    y: rf,
    type: 'bar',
    marker: { color: ['#64748B', '#F59E0B', '#2563EB', '#DC2626'] },
    text: rf.map((v) => fmtNum(Math.round(v || 0))),
    textposition: 'outside',
    textfont: { size: 10.5, color: '#1E293B' },
    cliponaxis: false,
    showlegend: false,
  }], {
    margin: { t: 18, r: 18, b: 32, l: 58 },
    xaxis: { title: '' },
    yaxis: { title: 'Kg Turno', range: [0, kgBarMax], gridcolor: '#F1F5F9' },
  }, { responsive: true, displayModeBar: false });
}

function selectDestrabeTurno(turnoKey) {
  const selT = document.getElementById('f-dest-turno');
  if (selT) selT.value = turnoKey;
  loadDestrabe();
}

function renderDestrabeRanking() {
  const tbl = document.getElementById('tbl-dest-ranking');
  if (!tbl || !STATE.destrabeData) return;
  const selKey = document.getElementById('f-dest-turno')?.value || '';
  const all = STATE.destrabeData.rows || [];
  let list = [];
  if (STATE.destRankMode === 'sobreproy') {
    list = all.filter((r) => r.es_sobreproy || r.subtipo_alerta === 'AZUL_SOBREPROY');
  } else if (STATE.destRankMode === 'subproy') {
    list = all.filter((r) => r.subtipo_alerta === 'ROJA_NUEVO' || r.subtipo_alerta === 'ROJA_COLA' || r.subtipo_alerta === 'AMBAR');
  } else {
    list = all.filter((r) => r.subtipo_alerta !== 'NORMAL');
  }
  list.sort((a, b) => (b.score_efectivo - a.score_efectivo) || (Math.abs(b.kg_proy_s - b.kg_real_s1) - Math.abs(a.kg_proy_s - a.kg_real_s1)));

  tbl.innerHTML = `
    <thead><tr>
      <th class="num">#</th><th>Turno</th><th>Dirección / Alerta</th><th class="num">Score</th>
      <th class="num">Proy S</th><th class="num">Real S-1</th><th class="num">Δ Proy vs S-1</th>
      <th class="num">Ratio Verde</th><th>Comportamiento Resumido</th>
    </tr></thead>
    <tbody>
      ${list.length === 0 ? '<tr><td colspan="9" class="muted" style="text-align:center;padding:18px;">Sin turnos en alerta para esta vista.</td></tr>' :
        list.slice(0, 40).map((r, idx) => {
          const isSp = r.es_sobreproy || r.subtipo_alerta === 'AZUL_SOBREPROY';
          const dirBadge = isSp
            ? '<span class="tag tag-blue">Sobreproyección (Freno)</span>'
            : '<span class="tag tag-rose">Subproyección (Destrabe)</span>';
          const dPct = r.delta_proy_vs_s1_pct;
          return `<tr data-tkey="${r.turno_key}" class="${selKey === r.turno_key ? 'row-selected' : ''}">
            <td class="num muted"><b>${idx + 1}</b></td>
            <td><b>${r.turno_key}</b></td>
            <td>${dirBadge}</td>
            <td class="num"><b>${r.score_efectivo}</b></td>
            <td class="num">${fmtNum(r.kg_proy_s)}</td>
            <td class="num">${fmtNum(r.kg_real_s1)}</td>
            <td class="num ${dPct != null ? (dPct >= 0 ? 'text-neg' : 'text-pos') : 'muted'}">${dPct != null ? (dPct > 0 ? '+' : '') + fmtPct(dPct) : '-'}</td>
            <td class="num">${r.ratio_verde != null ? r.ratio_verde.toFixed(2) + 'x' : '-'}</td>
            <td style="white-space:normal;max-width:360px;font-size:11.5px;color:#334155;">${r.diagnostico}</td>
          </tr>`;
        }).join('')}
    </tbody>
  `;
  tbl.querySelectorAll('tbody tr[data-tkey]').forEach((tr) => {
    tr.addEventListener('click', () => selectDestrabeTurno(tr.dataset.tkey));
  });
}

function renderDestrabeTable() {
  if (!STATE.destrabeData) return;
  const sub = document.getElementById('f-dest-subtipo').value;
  const rows = STATE.destrabeData.rows.filter((r) => !sub || r.subtipo_alerta === sub);

  // Gráfico 1: Matriz Stock Verde (X) vs Caída Proy vs S-1 (Y)
  const colorMap = {
    ROJA_NUEVO: '#DC2626',
    ROJA_COLA: '#9333EA',
    AMBAR: '#F59E0B',
    AZUL_SOBREPROY: '#2563EB',
    NORMAL: '#10B981',
  };
  const pts = rows.filter((r) => r.ratio_verde !== null && r.delta_proy_vs_s1_pct !== null);
  Plotly.newPlot('plot-destrabe-matriz', [{
    x: pts.map((r) => r.ratio_verde),
    y: pts.map((r) => r.delta_proy_vs_s1_pct),
    text: pts.map((r) => `${r.turno_key}<br>Score: ${r.score_efectivo}<br>${r.diagnostico}`),
    mode: 'markers',
    type: 'scatter',
    marker: {
      size: pts.map((r) => Math.max(8, Math.min(22, Math.sqrt(r.kg_proy_s / 80)))),
      color: pts.map((r) => colorMap[r.subtipo_alerta] || '#64748B'),
      opacity: 0.85,
      line: { color: '#FFFFFF', width: 1 },
    },
    hovertemplate: '%{text}<br>Ratio Verde: %{x:.2f}x | Δ Proy/S-1: %{y:+.1f}%<extra></extra>',
  }], {
    margin: { t: 16, r: 16, b: 44, l: 52 },
    xaxis: { title: 'Ratio Verdes / (F1 + F2)', zeroline: false },
    yaxis: { title: 'Δ% Proy vs Real S-1', zeroline: true },
    shapes: [
      { type: 'line', x0: 3.0, x1: 3.0, y0: -100, y1: 100, line: { color: '#EF4444', dash: 'dot', width: 1.2 } },
      { type: 'line', x0: 0, x1: 12, y0: -15, y1: -15, line: { color: '#EF4444', dash: 'dot', width: 1.2 } },
    ],
  }, { responsive: true, displayModeBar: false });

  // Gráfico 2: Semáforo de Sesgo en Turnos Hermanos S-1 por Módulo-Variedad
  const grpHerm = {};
  rows.forEach((r) => {
    if (r.sesgo_hermanos_s1 === null) return;
    const k = `M${r.mod_base} · ${r.var_base}`;
    if (!grpHerm[k]) grpHerm[k] = { sum: 0, n: 0 };
    grpHerm[k].sum += r.sesgo_hermanos_s1;
    grpHerm[k].n += 1;
  });
  const hermArr = Object.entries(grpHerm)
    .map(([label, v]) => ({ label, avg: v.sum / v.n }))
    .sort((a, b) => a.avg - b.avg)
    .slice(-16);

  Plotly.newPlot('plot-destrabe-hermanos', [{
    y: hermArr.map((x) => x.label),
    x: hermArr.map((x) => x.avg),
    type: 'bar',
    orientation: 'h',
    marker: {
      color: hermArr.map((x) => (x.avg >= 20 ? '#DC2626' : x.avg >= 10 ? '#F59E0B' : x.avg <= -15 ? '#2563EB' : '#10B981')),
    },
    hovertemplate: '%{y}: %{x:+.1f}%<extra></extra>',
  }], {
    margin: { t: 16, r: 20, b: 40, l: 130 },
    xaxis: { title: 'Sesgo Promedio S-1 (%)', zeroline: true },
  }, { responsive: true, displayModeBar: false });

  const selKey = document.getElementById('f-dest-turno')?.value || '';
  const tblDest = document.getElementById('tbl-destrabe');
  tblDest.innerHTML = `
    <thead><tr>
      <th>Turno</th><th>Programa</th><th class="num">Proy S</th><th class="num">Real S-1</th>
      <th class="num">Ratio Verde</th><th class="num">Δ Proy/S-1</th><th class="num">Err S-1</th>
      <th class="num">Hermanos</th><th>Alerta</th><th>Diagnóstico</th>
    </tr></thead>
    <tbody>
      ${rows.map((r) => `<tr data-tkey="${r.turno_key}" class="${selKey === r.turno_key ? 'row-selected' : ''}">
        <td><b>${r.turno_key}</b></td>
        <td class="muted">${r.programa.replace('Kg ', '')}</td>
        <td class="num">${fmtNum(r.kg_proy_s)}</td>
        <td class="num">${fmtNum(r.kg_real_s1)}</td>
        <td class="num">${r.ratio_verde !== null ? r.ratio_verde.toFixed(2) + 'x' : '-'}</td>
        <td class="num">${r.delta_proy_vs_s1_pct !== null ? fmtPct(r.delta_proy_vs_s1_pct) : '-'}</td>
        <td class="num">${r.err_s1_pct !== null ? fmtPct(r.err_s1_pct) : '-'}</td>
        <td class="num">${r.sesgo_hermanos_s1 !== null ? fmtPct(r.sesgo_hermanos_s1) : '-'}</td>
        <td>${badgeAlerta(r.subtipo_alerta, r.score_efectivo)}</td>
        <td style="white-space:normal;max-width:340px;">${r.diagnostico}</td>
      </tr>`).join('')}
    </tbody>
  `;
  tblDest.querySelectorAll('tbody tr[data-tkey]').forEach((tr) => {
    tr.addEventListener('click', () => selectDestrabeTurno(tr.dataset.tkey));
  });
}

// =============================================================================
// ESCENARIOS
// =============================================================================
function renderEscenariosTable(list) {
  const el = document.getElementById('tbl-escenarios');
  el.innerHTML = `
    <thead><tr><th>Nombre</th><th>Sem</th><th>Rango</th><th class="num">Total Ajustado</th><th>Fecha</th><th>Acciones</th></tr></thead>
    <tbody>
      ${(list || []).map((e) => `<tr>
        <td><b>${e.nombre}</b><div class="muted" style="font-size:11px;">${e.descripcion || ''}</div></td>
        <td>S${e.semana}</td>
        <td>${e.dia_desde} → ${e.dia_hasta}</td>
        <td class="num">${fmtNum(e.cosecha_ajustada_tot)} kg</td>
        <td class="muted">${e.fecha_creacion}</td>
        <td>
          <button class="btn-ajustar-semana btn-load-esc" style="height:24px;padding:0 8px;font-size:11px;" data-id="${e.id_escenario}">Cargar</button>
          <button class="btn-deshacer-ajuste btn-borrar-manuales btn-del-esc" style="height:24px;padding:0 7px;font-size:11px;" data-id="${e.id_escenario}">✕</button>
        </td>
      </tr>`).join('')}
    </tbody>
  `;
  el.querySelectorAll('.btn-load-esc').forEach((b) => {
    b.addEventListener('click', async () => {
      const msg = await invoke('load_escenario', { idEscenario: b.dataset.id });
      showToast(msg);
      closeModal('modal-escenarios');
      await refreshActiveTab();
    });
  });
  el.querySelectorAll('.btn-del-esc').forEach((b) => {
    b.addEventListener('click', async () => {
      await invoke('delete_escenario', { idEscenario: b.dataset.id });
      const boot = await invoke('get_bootstrap');
      populateEscenariosSelect(boot.escenarios);
      showToast('Escenario eliminado');
    });
  });
}

async function persistQuickParams(extra = {}) {
  const p = {
    modo_frecuencia: document.getElementById('p-modo').value,
    sensibilidad_floral: parseFloat(document.getElementById('p-sens').value) || 100,
    umbral_avance: parseFloat(document.getElementById('menu-umbral-s1').value) || 15,
    elasticidad_frec: parseFloat(document.getElementById('p-elast').value) || 70,
    omitir_techo_destrabe: document.getElementById('menu-switch-destrabe').checked,
    frecuencias_mv: extra.frecuencias_mv || [],
    maduracion_mv: extra.maduracion_mv || [],
    maduracion_turno: [],
    porcentajes_rocio: extra.porcentajes_rocio || [],
  };
  document.getElementById('p-umbral').value = p.umbral_avance;
  await invoke('update_parametros', { params: p });
  const boot = await invoke('get_bootstrap');
  STATE.bootstrap = boot;
  showToast('Configuración actualizada');
  await refreshActiveTab();
}

function updateFrecSimBar() {
  const el = document.getElementById('frec-sim-bar');
  if (!el) return;
  const elast = parseFloat(document.getElementById('p-elast')?.value || '70') || 70;
  const f6 = (1 + (-1 / 7) * (elast / 100)) * 100 - 100;
  const f8 = (1 + (1 / 7) * (elast / 100)) * 100 - 100;
  const f9 = (1 + (2 / 7) * (elast / 100)) * 100 - 100;
  el.innerHTML = `<b>Simulación de elasticidad (${elast}% sobre base 7d):</b> 6 días: <b class="text-neg">${f6.toFixed(1)}%</b> • 7 días: <b>0.0%</b> • 8 días: <b class="text-pos">+${f8.toFixed(1)}%</b> • 9 días: <b class="text-pos">+${f9.toFixed(1)}%</b>`;
}

function openFrecuenciasModal() {
  const list = STATE.bootstrap?.parametros?.frecuencias_mv || [];
  updateFrecSimBar();
  const grid = document.getElementById('frec-mv-grid');
  grid.innerHTML = list.length === 0
    ? '<div class="muted" style="grid-column:1/-1;padding:12px;">Sin frecuencias manuales guardadas. Usa "Actualizar en base al histórico" para poblarlas.</div>'
    : list.map((f, i) => `
      <div class="param-card-mini">
        <label>M${f.modulo} · ${f.variedad}</label>
        <input type="number" class="frec-mv-inp" data-mod="${f.modulo}" data-var="${f.variedad}" min="1" max="15" step="1" value="${Math.round(f.frecuencia_dias || 7)}" />
      </div>
    `).join('');
  openModal('modal-frecuencias');
}

function openRocioModal() {
  const cur = STATE.bootstrap?.parametros?.porcentajes_rocio || [];
  const mods = (STATE.bootstrap?.modulos || ['1', '2', '3', '4', '5', '6', '7', '8', '9.1', '9.2', '10', '11.1', '11.2', '12', '13', '14']);
  const byMod = {};
  cur.forEach((r) => { byMod[String(r.modulo)] = r; });
  const grid = document.getElementById('rocio-mod-grid');
  grid.innerHTML = mods.map((m) => {
    const r = byMod[String(m)] || { pct_pasada_lun: 60, pct_pasada_mar: 60 };
    return `<div class="param-card-mini">
      <label>Módulo ${m}</label>
      <div style="display:grid;grid-template-columns:1fr 1fr;gap:6px;">
        <div><span style="font-size:10px;color:#64748B;">Lun→Jue %</span><input type="number" class="rocio-lun-inp" data-mod="${m}" min="10" max="100" value="${Math.round(r.pct_pasada_lun || 60)}" /></div>
        <div><span style="font-size:10px;color:#64748B;">Mar→Vie %</span><input type="number" class="rocio-mar-inp" data-mod="${m}" min="10" max="100" value="${Math.round(r.pct_pasada_mar || 60)}" /></div>
      </div>
    </div>`;
  }).join('');
  openModal('modal-rocio');
}

function openMaduracionModal() {
  const list = STATE.bootstrap?.parametros?.maduracion_mv || [];
  const nCal = (STATE.bootstrap?.parametros?.maduracion_turno || []).length;
  document.getElementById('lbl-calibrados-count').textContent = `${nCal} turnos calibrados`;
  const grid = document.getElementById('mad-mv-grid');
  grid.innerHTML = list.length === 0
    ? '<div class="muted" style="grid-column:1/-1;padding:12px;">Usa "Calibrar Todos los Turnos (Auto Pearson)" para optimizar días de maduración.</div>'
    : list.map((m) => `
      <div class="param-card-mini">
        <label>M${m.modulo} · ${m.variedad}</label>
        <input type="number" class="mad-mv-inp" data-mod="${m.modulo}" data-var="${m.variedad}" min="35" max="120" step="1" value="${Math.round(m.dias_maduracion || 63)}" />
      </div>
    `).join('');
  openModal('modal-maduracion');
}

document.addEventListener('DOMContentLoaded', () => {
  // Dropdown Más Opciones
  const menuEl = document.getElementById('menu-more-options');
  document.getElementById('btn-toggle-more').addEventListener('click', (e) => {
    e.stopPropagation();
    menuEl.classList.toggle('open');
  });
  document.addEventListener('click', (e) => {
    if (!menuEl.contains(e.target) && e.target.id !== 'btn-toggle-more') {
      menuEl.classList.remove('open');
    }
  });

  // Tabs
  document.querySelectorAll('.tab-btn').forEach((btn) => {
    btn.addEventListener('click', () => {
      document.querySelectorAll('.tab-btn').forEach((x) => x.classList.remove('active'));
      document.querySelectorAll('.tab-panel').forEach((x) => x.classList.remove('active'));
      btn.classList.add('active');
      STATE.activeTab = btn.dataset.tab;
      document.getElementById(`tab-${STATE.activeTab}`).classList.add('active');
      refreshActiveTab();
    });
  });

  // Vista Real vs Ajustado
  ['btn-vista-real', 'btn-vista-ajustado'].forEach((id) => {
    document.getElementById(id).addEventListener('click', (e) => {
      STATE.modoVista = e.currentTarget.dataset.vista;
      document.getElementById('btn-vista-real').classList.toggle('active', STATE.modoVista === 'real');
      document.getElementById('btn-vista-ajustado').classList.toggle('active', STATE.modoVista === 'ajustado');
      refreshActiveTab();
    });
  });

  // Filtros (conectados en cascada igual que app.R)
  document.getElementById('f-campana').addEventListener('change', (e) => {
    const camp = e.target.value;
    populateSemanas(camp);
    ['f-breeder', 'f-grupo', 'f-modulo', 'f-turno', 'f-variedad'].forEach((id) => {
      const el = document.getElementById(id);
      if (el) el.value = '';
    });
    syncCascadingFilters();
    populateEscenariosSelect();
    refreshActiveTab();
  });
  document.getElementById('f-semana').addEventListener('change', (e) => {
    const ms = document.getElementById('mapa-semana');
    if (ms) ms.value = e.target.value;
    populateEscenariosSelect();
    refreshActiveTab();
  });
  document.getElementById('mapa-semana').addEventListener('change', loadRutas);
  document.getElementById('mapa-pasada').addEventListener('change', loadRutas);
  ['btn-mapa-real', 'btn-mapa-ajustado'].forEach((id) => {
    document.getElementById(id).addEventListener('click', (e) => {
      STATE.mapVista = e.currentTarget.dataset.mv;
      document.getElementById('btn-mapa-real').classList.toggle('active', STATE.mapVista === 'real');
      document.getElementById('btn-mapa-ajustado').classList.toggle('active', STATE.mapVista === 'ajustado');
      loadRutas();
    });
  });
  document.getElementById('btn-map-fullscreen').addEventListener('click', () => {
    const el = document.getElementById('map-card-container');
    if (!document.fullscreenElement) el.requestFullscreen?.();
    else document.exitFullscreen?.();
    setTimeout(() => STATE.mapInstance?.resize(), 200);
  });
  ['f-breeder', 'f-grupo', 'f-modulo', 'f-turno', 'f-variedad'].forEach((id) => {
    document.getElementById(id)?.addEventListener('change', () => {
      syncCascadingFilters();
      refreshActiveTab();
    });
  });
  ['aj-desde', 'aj-hasta'].forEach((id) => {
    document.getElementById(id)?.addEventListener('change', refreshActiveTab);
  });
  document.getElementById('f-search').addEventListener('input', renderDetalleTable);
  document.getElementById('f-dest-subtipo').addEventListener('change', renderDestrabeTable);
  document.getElementById('f-dest-turno')?.addEventListener('change', loadDestrabe);
  document.querySelectorAll('#dest-rank-switch [data-rank]').forEach((b) => {
    b.addEventListener('click', () => {
      STATE.destRankMode = b.dataset.rank;
      document.querySelectorAll('#dest-rank-switch [data-rank]').forEach((x) => x.classList.toggle('active', x === b));
      renderDestrabeRanking();
    });
  });
  document.querySelectorAll('#dest-fase-switch [data-fase]').forEach((b) => {
    b.addEventListener('click', () => {
      STATE.destFase = b.dataset.fase;
      document.querySelectorAll('#dest-fase-switch [data-fase]').forEach((x) => x.classList.toggle('active', x === b));
      if (STATE.destrabeData?.diagnostico) renderDestrabeDiagCharts(STATE.destrabeData.diagnostico);
    });
  });

  // Switches de Tab 2: Resumen
  document.getElementById('sel-escenario-resumen')?.addEventListener('change', loadResumen);
  document.querySelectorAll('[data-res-alcance]').forEach((b) => {
    b.addEventListener('click', () => {
      STATE.resAlcance = b.dataset.resAlcance;
      document.querySelectorAll('[data-res-alcance]').forEach((x) => x.classList.toggle('active', x === b));
      loadResumen();
    });
  });
  document.querySelectorAll('[data-res-forma]').forEach((b) => {
    b.addEventListener('click', () => {
      STATE.resForma = b.dataset.resForma;
      document.querySelectorAll('[data-res-forma]').forEach((x) => x.classList.toggle('active', x === b));
      ['variedad', 'modulo_variedad', 'programa'].forEach((fm) => {
        const el = document.getElementById(`res-forma-${fm}`);
        if (el) el.style.display = STATE.resForma === fm ? 'block' : 'none';
      });
    });
  });
  document.querySelectorAll('[data-res-modo]').forEach((b) => {
    b.addEventListener('click', () => {
      STATE.resModo = b.dataset.resModo;
      document.querySelectorAll('[data-res-modo]').forEach((x) => x.classList.toggle('active', x === b));
      loadResumen();
    });
  });
  document.getElementById('btn-export-resumen-xlsx').addEventListener('click', async () => {
    const path = await invoke('export_ajuste_excel', { filters: getFilters() });
    showToast(`Excel guardado: ${path}`);
  });
  document.getElementById('btn-png-todos').addEventListener('click', () => openModal('modal-png-todos'));

  const exportResumenPngs = async (mode) => {
    closeModal('modal-png-todos');
    const prev = STATE.resForma;
    const canvases = [];
    for (const fm of ['variedad', 'modulo_variedad', 'programa']) {
      ['variedad', 'modulo_variedad', 'programa'].forEach((x) => {
        const el = document.getElementById(`res-forma-${x}`);
        if (el) el.style.display = x === fm ? 'block' : 'none';
      });
      await new Promise((r) => setTimeout(r, 80));
      const c = await html2canvas(document.getElementById(`res-forma-${fm}`), { scale: 1.5, backgroundColor: '#FFFFFF' });
      canvases.push({ fm, c });
      if (mode === 'individuales' || mode === 'todo') {
        await invoke('save_png_downloads', { prefix: `Resumen_${fm}_S${getFilters().semana}`, base64Png: c.toDataURL('image/png') });
      }
    }
    if (mode === 'consolidado' || mode === 'todo') {
      const w = Math.max(...canvases.map((x) => x.c.width));
      const h = canvases.reduce((a, x) => a + x.c.height + 24, 24);
      const out = document.createElement('canvas');
      out.width = w; out.height = h;
      const ctx = out.getContext('2d');
      ctx.fillStyle = '#FFFFFF';
      ctx.fillRect(0, 0, w, h);
      let y = 12;
      for (const { c } of canvases) {
        ctx.drawImage(c, 0, y);
        y += c.height + 24;
      }
      await invoke('save_png_downloads', { prefix: `Resumen_Consolidado_S${getFilters().semana}`, base64Png: out.toDataURL('image/png') });
    }
    ['variedad', 'modulo_variedad', 'programa'].forEach((x) => {
      const el = document.getElementById(`res-forma-${x}`);
      if (el) el.style.display = x === prev ? 'block' : 'none';
    });
    showToast('Imagen(es) PNG guardadas en Descargas');
  };
  document.getElementById('btn-png-opt-consolidado')?.addEventListener('click', () => exportResumenPngs('consolidado'));
  document.getElementById('btn-png-opt-individuales')?.addEventListener('click', () => exportResumenPngs('individuales'));
  document.getElementById('btn-png-opt-todo')?.addEventListener('click', () => exportResumenPngs('todo'));

  // Switches de Tab 3: Comparativo
  document.querySelectorAll('[data-comp-enfoque]').forEach((b) => {
    b.addEventListener('click', () => {
      STATE.compEnfoque = b.dataset.compEnfoque;
      document.querySelectorAll('[data-comp-enfoque]').forEach((x) => x.classList.toggle('active', x === b));
      loadComparativo();
    });
  });
  ['comp-escenario', 'comp-termino', 'comp-pasada', 'comp-criterio'].forEach((id) => {
    document.getElementById(id)?.addEventListener('change', loadComparativo);
  });
  document.getElementById('comp-metrica')?.addEventListener('change', renderComparativoView);
  document.getElementById('btn-export-comp-xlsx')?.addEventListener('click', async () => {
    const escId = document.getElementById('comp-escenario')?.value || '__actual__';
    const path = await invoke('export_comparativo_excel', { filters: getFilters({ escenario_id: escId }) });
    showToast(`Excel auditoría guardado: ${path}`);
  });
  document.getElementById('btn-png-comp').addEventListener('click', async () => {
    const canvas = await html2canvas(document.getElementById('tab-comparativo'), { scale: 1.5, backgroundColor: '#FFFFFF' });
    const path = await invoke('save_png_downloads', { prefix: `Comparativo_S${getFilters().semana}`, base64Png: canvas.toDataURL('image/png') });
    showToast(`PNG guardado: ${path}`);
  });

  // Switches de Tab 4: Fenología
  document.querySelectorAll('[data-feno-unit]').forEach((b) => {
    b.addEventListener('click', () => {
      STATE.fenoUnit = b.dataset.fenoUnit;
      document.querySelectorAll('[data-feno-unit]').forEach((x) => x.classList.toggle('active', x === b));
      renderFenologiaView();
    });
  });
  ['feno-capa-rend', 'feno-capa-flor', 'feno-capa-frec'].forEach((id) => {
    document.getElementById(id)?.addEventListener('change', renderFenologiaView);
  });

  // Pills de Tab 6: Conciliación
  document.querySelectorAll('[data-concil-f]').forEach((b) => {
    b.addEventListener('click', () => {
      STATE.concilFiltro = b.dataset.concilF;
      document.querySelectorAll('[data-concil-f]').forEach((x) => x.classList.toggle('active', x === b));
      renderConcilTable();
    });
  });

  document.getElementById('btn-reset-filters').addEventListener('click', () => {
    ['f-breeder', 'f-grupo', 'f-modulo', 'f-turno', 'f-variedad', 'f-search'].forEach((id) => {
      const el = document.getElementById(id);
      if (el) el.value = '';
    });
    syncCascadingFilters();
    refreshActiveTab();
  });

  // Toolbar Ajuste Semanal (5 acciones exactas de app.R)
  document.getElementById('btn-run-auto').addEventListener('click', async () => {
    const res = await invoke('run_auto_ajuste', {
      req: {
        filters: getFilters(),
        dia_desde: document.getElementById('aj-desde').value,
        dia_hasta: document.getElementById('aj-hasta').value,
        sobreescribir_manuales: false,
        modo_reajuste: false,
      },
    });
    STATE.modoVista = 'ajustado';
    document.getElementById('btn-vista-real').classList.remove('active');
    document.getElementById('btn-vista-ajustado').classList.add('active');
    showToast(res.mensaje);
    await refreshActiveTab();
  });

  document.getElementById('btn-reajuste').addEventListener('click', async () => {
    const res = await invoke('run_auto_ajuste', {
      req: {
        filters: getFilters(),
        dia_desde: document.getElementById('aj-desde').value,
        dia_hasta: document.getElementById('aj-hasta').value,
        sobreescribir_manuales: false,
        modo_reajuste: true,
      },
    });
    showToast(res.mensaje);
    await refreshActiveTab();
  });

  document.getElementById('btn-run-2da-pasada')?.addEventListener('click', async () => {
    const res = await invoke('run_ajuste_segunda_pasada', {
      req: {
        filters: getFilters(),
        dia_desde: document.getElementById('aj-desde').value,
        dia_hasta: document.getElementById('aj-hasta').value,
        sobreescribir_manuales: false,
        modo_reajuste: false,
      },
    });
    STATE.modoVista = 'ajustado';
    document.getElementById('btn-vista-real')?.classList.remove('active');
    document.getElementById('btn-vista-ajustado')?.classList.add('active');
    showToast(res.mensaje);
    await refreshActiveTab();
  });

  document.getElementById('btn-deshacer').addEventListener('click', async () => {
    const f = getFilters();
    const msg = await invoke('clear_tipo_semana', { filters: f, tipo: 'automatico' });
    showToast(msg);
    await refreshActiveTab();
  });

  document.getElementById('btn-borrar-manual').addEventListener('click', async () => {
    const f = getFilters();
    if (!confirm(`¿Borrar las ediciones MANUALES de los turnos filtrados en la Semana ${f.semana}?`)) return;
    const msg = await invoke('clear_tipo_semana', { filters: f, tipo: 'manual' });
    showToast(msg);
    await refreshActiveTab();
  });

  document.getElementById('btn-eliminar-dia').addEventListener('click', async () => {
    const dia = prompt('¿Qué día deseas eliminar en los turnos filtrados? (Lunes, Martes, Miércoles, Jueves, Viernes, Sábado)', document.getElementById('aj-desde').value);
    if (!dia) return;
    const f = getFilters();
    const msg = await invoke('clear_dia_semana', { filters: f, dia: dia.trim() });
    showToast(msg);
    await refreshActiveTab();
  });

  // Modal Edición de Celda (Registrar Cosecha: mover día, kilos directos / rend×ha, 1ª/2ª pasada, nota)
  document.querySelectorAll('#edit-day-switch [data-edit-dia]').forEach((b) => {
    b.addEventListener('click', () => {
      if (!STATE.editCtx) return;
      STATE.editCtx.targetDia = b.dataset.editDia;
      document.querySelectorAll('#edit-day-switch [data-edit-dia]').forEach((x) => x.classList.toggle('active', x === b));
      document.getElementById('edit-cell-title').textContent = `Registrar Cosecha • ${STATE.editCtx.targetDia}`;
      updateImplicitRendPreview();
    });
  });
  document.querySelectorAll('#edit-pasada-switch [data-edit-pas]').forEach((b) => {
    b.addEventListener('click', () => {
      if (!STATE.editCtx) return;
      STATE.editCtx.pasada = parseInt(b.dataset.editPas, 10) || 1;
      document.querySelectorAll('#edit-pasada-switch [data-edit-pas]').forEach((x) => x.classList.toggle('active', x === b));
      syncEditModalPasadaFields();
    });
  });
  document.getElementById('mode-kg-btn').addEventListener('click', () => {
    STATE.editMode = 'kg';
    document.getElementById('mode-kg-btn').classList.add('active');
    document.getElementById('mode-rend-btn').classList.remove('active');
    document.getElementById('edit-mode-kg').style.display = 'block';
    document.getElementById('edit-mode-rend').style.display = 'none';
    updateImplicitRendPreview();
  });
  document.getElementById('mode-rend-btn').addEventListener('click', () => {
    STATE.editMode = 'rend';
    document.getElementById('mode-rend-btn').classList.add('active');
    document.getElementById('mode-kg-btn').classList.remove('active');
    document.getElementById('edit-mode-kg').style.display = 'none';
    document.getElementById('edit-mode-rend').style.display = 'block';
    updateCalcKgPreview();
  });
  document.getElementById('edit-kg-input').addEventListener('input', updateImplicitRendPreview);
  document.getElementById('edit-rend-input').addEventListener('input', updateCalcKgPreview);
  document.getElementById('edit-ha-input').addEventListener('input', updateCalcKgPreview);

  document.getElementById('btn-cell-save').addEventListener('click', async () => {
    if (!STATE.editCtx) return;
    const { row, origDia, targetDia, orig, haDisp, pasada } = STATE.editCtx;
    const nota = (document.getElementById('edit-nota-input')?.value || '').trim();
    let valor = 0;
    let haAsig = haDisp;
    let motivo = nota || 'Edición manual del usuario';
    if (STATE.editMode === 'kg') {
      valor = parseFloat(document.getElementById('edit-kg-input').value);
    } else {
      const r = parseFloat(document.getElementById('edit-rend-input').value) || 0;
      const h = parseFloat(document.getElementById('edit-ha-input').value) || 0;
      valor = r * h;
      haAsig = h;
      motivo = nota || `Edición manual (${r.toFixed(0)} kg/ha × ${h.toFixed(2)} ha)`;
    }
    if (Number.isNaN(valor)) { showToast('Ingresa un número válido'); return; }
    const f = getFilters();
    // Si el usuario movió SOLO esta pasada a otro día, limpiar SOLO esta pasada del día original (preservando la otra pasada!)
    if (targetDia !== origDia && orig !== 'sap') {
      await invoke('edit_cell_value', {
        req: {
          campana: f.campana, semana: f.semana, sector: row.sector,
          modulo: row.modulo, turno: row.turno, variedad: row.variedad,
          dia: origDia, valor: null, motivo: null, pasada,
        },
      });
    }
    await invoke('edit_cell_value', {
      req: {
        campana: f.campana, semana: f.semana, sector: row.sector,
        modulo: row.modulo, turno: row.turno, variedad: row.variedad,
        dia: targetDia, valor, motivo, pasada, ha_asignada: haAsig,
      },
    });
    closeModal('modal-edit-cell');
    showToast(targetDia !== origDia
      ? `Movida solo ${pasada}ª Pasada (${origDia} → ${targetDia}): ${fmtNum(valor, 1)} kg`
      : `Guardada ${pasada}ª Pasada en ${targetDia}: ${fmtNum(valor, 1)} kg`);
    await refreshActiveTab();
  });

  document.getElementById('btn-cell-clear-pasada')?.addEventListener('click', async () => {
    if (!STATE.editCtx) return;
    const { row, origDia, pasada } = STATE.editCtx;
    const f = getFilters();
    await invoke('edit_cell_value', {
      req: {
        campana: f.campana, semana: f.semana, sector: row.sector,
        modulo: row.modulo, turno: row.turno, variedad: row.variedad,
        dia: origDia, valor: null, motivo: null, pasada,
      },
    });
    closeModal('modal-edit-cell');
    showToast(`Eliminada solo ${pasada}ª Pasada de ${origDia}`);
    await refreshActiveTab();
  });

  document.getElementById('btn-cell-restore').addEventListener('click', async () => {
    if (!STATE.editCtx) return;
    const { row, origDia } = STATE.editCtx;
    const f = getFilters();
    await invoke('edit_cell_value', {
      req: {
        campana: f.campana, semana: f.semana, sector: row.sector,
        modulo: row.modulo, turno: row.turno, variedad: row.variedad,
        dia: origDia, valor: null, motivo: null,
      },
    });
    closeModal('modal-edit-cell');
    showToast(`Celda ${origDia} restaurada a SAP`);
    await refreshActiveTab();
  });

  // Escenarios desde toolbar y modal
  document.getElementById('sel-escenario-bar').addEventListener('change', async (e) => {
    if (e.target.value === '__actual__') return;
    const msg = await invoke('load_escenario', { idEscenario: e.target.value });
    showToast(msg);
    await refreshActiveTab();
  });
  document.getElementById('btn-guardar-esc-bar').addEventListener('click', () => openModal('modal-escenarios'));
  document.getElementById('btn-manage-esc').addEventListener('click', () => openModal('modal-escenarios'));
  document.getElementById('btn-save-esc').addEventListener('click', async () => {
    const nombre = document.getElementById('esc-nombre').value.trim();
    if (!nombre) { showToast('Ingresa un nombre para el escenario'); return; }
    await invoke('save_escenario', {
      nombre,
      descripcion: document.getElementById('esc-desc').value.trim(),
      filters: getFilters(),
      diaDesde: document.getElementById('aj-desde').value,
      diaHasta: document.getElementById('aj-hasta').value,
    });
    document.getElementById('esc-nombre').value = '';
    document.getElementById('esc-desc').value = '';
    const boot = await invoke('get_bootstrap');
    populateEscenariosSelect(boot.escenarios);
    showToast(`Escenario "${nombre}" guardado`);
  });

  // Menú Más Opciones: switches, umbral y todos los modales (Agrupar, Frecuencias, Rocío, Maduración, Kg/Ha)
  document.getElementById('menu-umbral-s1').addEventListener('change', () => persistQuickParams());
  document.getElementById('menu-switch-destrabe').addEventListener('change', () => persistQuickParams());
  const syncAjusteSemanaLock = () => {
    const allowAny = document.getElementById('menu-switch-cualquier-sem')?.checked ?? true;
    const semAct = STATE.bootstrap?.default_semana;
    const semSel = parseInt(document.getElementById('f-semana')?.value || String(semAct || 51), 10);
    const locked = !allowAny && semAct != null && semSel !== semAct;
    ['btn-run-auto', 'btn-reajuste'].forEach((id) => {
      const b = document.getElementById(id);
      if (b) {
        b.disabled = locked;
        b.style.opacity = locked ? '0.45' : '';
        b.title = locked ? `Activa "Ajustar cualquier semana" en ⋮ para simular fuera de S${semAct}` : '';
      }
    });
  };
  document.getElementById('menu-switch-cualquier-sem')?.addEventListener('change', syncAjusteSemanaLock);
  document.getElementById('f-semana')?.addEventListener('change', syncAjusteSemanaLock);

  document.getElementById('btn-open-agrupar')?.addEventListener('click', () => {
    menuEl.classList.remove('open');
    openModal('modal-agrupar');
  });
  document.getElementById('btn-agrupar-reset')?.addEventListener('click', () => {
    document.querySelectorAll('#agrupar-checks input[type="checkbox"]').forEach((c) => {
      c.checked = c.value !== 'Válvula';
    });
  });
  document.getElementById('btn-agrupar-aplicar')?.addEventListener('click', () => {
    const sel = [];
    document.querySelectorAll('#agrupar-checks input[type="checkbox"]:checked').forEach((c) => sel.push(c.value));
    STATE.agruparPor = sel.length > 0 ? sel : ['Sector', 'Módulo', 'Turno', 'Variedad', 'Tipo', 'Breeder'];
    document.getElementById('badge-agrupar-count').textContent = `${STATE.agruparPor.length}/7`;
    closeModal('modal-agrupar');
    refreshActiveTab();
  });

  document.getElementById('btn-open-frecuencias')?.addEventListener('click', () => {
    menuEl.classList.remove('open');
    openFrecuenciasModal();
  });
  document.getElementById('p-elast')?.addEventListener('input', updateFrecSimBar);
  document.getElementById('btn-frec-hist')?.addEventListener('click', async () => {
    const f = getFilters();
    const msg = await invoke('actualizar_frecuencias_historico', { campana: f.campana, semana: f.semana });
    const boot = await invoke('get_bootstrap');
    STATE.bootstrap = boot;
    openFrecuenciasModal();
    showToast(msg);
  });
  document.getElementById('btn-frec-reset')?.addEventListener('click', () => {
    document.querySelectorAll('.frec-mv-inp').forEach((inp) => {
      inp.value = inp.dataset.var === 'ROCIO' ? '3' : '7';
    });
  });
  document.getElementById('btn-save-frecuencias')?.addEventListener('click', async () => {
    const frecuencias_mv = [];
    document.querySelectorAll('.frec-mv-inp').forEach((inp) => {
      frecuencias_mv.push({ modulo: inp.dataset.mod, variedad: inp.dataset.var, frecuencia_dias: parseFloat(inp.value) || 7 });
    });
    await persistQuickParams({ frecuencias_mv });
    closeModal('modal-frecuencias');
  });

  document.getElementById('btn-open-rocio')?.addEventListener('click', () => {
    menuEl.classList.remove('open');
    openRocioModal();
  });
  document.getElementById('btn-rocio-apply-all')?.addEventListener('click', () => {
    const v = parseFloat(document.getElementById('rocio-bulk-pct').value) || 60;
    document.querySelectorAll('.rocio-lun-inp, .rocio-mar-inp').forEach((inp) => { inp.value = String(v); });
  });
  document.getElementById('btn-rocio-reset60')?.addEventListener('click', () => {
    document.getElementById('rocio-bulk-pct').value = '60';
    document.querySelectorAll('.rocio-lun-inp, .rocio-mar-inp').forEach((inp) => { inp.value = '60'; });
  });
  document.getElementById('btn-save-rocio')?.addEventListener('click', async () => {
    const porcentajes_rocio = [];
    document.querySelectorAll('.rocio-lun-inp').forEach((inp) => {
      const m = inp.dataset.mod;
      const marInp = document.querySelector(`.rocio-mar-inp[data-mod="${m}"]`);
      porcentajes_rocio.push({
        modulo: m,
        pct_pasada_lun: parseFloat(inp.value) || 60,
        pct_pasada_mar: parseFloat(marInp?.value) || 60,
      });
    });
    await persistQuickParams({ porcentajes_rocio });
    closeModal('modal-rocio');
  });

  document.getElementById('btn-open-maduracion')?.addEventListener('click', () => {
    menuEl.classList.remove('open');
    openMaduracionModal();
  });
  document.getElementById('btn-calibrar-auto')?.addEventListener('click', async () => {
    const f = getFilters();
    const msg = await invoke('calibrar_maduracion_auto', { campana: f.campana });
    const boot = await invoke('get_bootstrap');
    STATE.bootstrap = boot;
    openMaduracionModal();
    showToast(msg);
  });
  document.getElementById('btn-limpiar-calibracion')?.addEventListener('click', async () => {
    const msg = await invoke('limpiar_maduracion_turnos');
    const boot = await invoke('get_bootstrap');
    STATE.bootstrap = boot;
    openMaduracionModal();
    showToast(msg);
  });
  document.getElementById('btn-save-maduracion')?.addEventListener('click', async () => {
    document.getElementById('menu-umbral-s1').value = document.getElementById('p-umbral').value;
    const maduracion_mv = [];
    document.querySelectorAll('.mad-mv-inp').forEach((inp) => {
      maduracion_mv.push({ modulo: inp.dataset.mod, variedad: inp.dataset.var, dias_maduracion: parseFloat(inp.value) || 63 });
    });
    await persistQuickParams({ maduracion_mv });
    closeModal('modal-maduracion');
  });

  // Modal Kg/Ha directo (Ajustar Rendimiento por Pasada con días y porcentajes editables)
  document.getElementById('kgha-modal-input')?.addEventListener('input', renderKgHaModalDist);
  document.getElementById('kgha-usar-proy-link')?.addEventListener('click', (e) => {
    e.preventDefault();
    if (!STATE.kghaCtx) return;
    document.getElementById('kgha-modal-input').value = Number(STATE.kghaCtx.row.rend_proy || 0).toFixed(2);
    renderKgHaModalDist();
  });
  document.getElementById('btn-save-kgha')?.addEventListener('click', async () => {
    if (!STATE.kghaCtx) return;
    const { row, pas, ha, origDays, selectedDays, pcts } = STATE.kghaCtx;
    const val = parseFloat(document.getElementById('kgha-modal-input').value);
    if (Number.isNaN(val) || val < 0) { showToast('Ingresa un rendimiento válido'); return; }
    if (selectedDays.length === 0) { showToast('Selecciona al menos un día'); return; }
    const f = getFilters();
    const totKg = val * ha;
    const pctSum = selectedDays.reduce((a, d) => a + (Number(pcts[d]) || 0), 0) || 100;

    // Limpiar días originales que fueron removidos
    for (const d of origDays) {
      if (!selectedDays.includes(d)) {
        await invoke('edit_cell_value', {
          req: {
            campana: f.campana, semana: f.semana, sector: row.sector,
            modulo: row.modulo, turno: row.turno, variedad: row.variedad,
            dia: d, valor: null, motivo: null,
          },
        });
      }
    }
    // Guardar cada día seleccionado como edición manual proporcional
    for (const d of selectedDays) {
      const frac = (Number(pcts[d]) || 0) / pctSum;
      const kgDia = totKg * frac;
      const haDia = ha * frac;
      await invoke('edit_cell_value', {
        req: {
          campana: f.campana, semana: f.semana, sector: row.sector,
          modulo: row.modulo, turno: row.turno, variedad: row.variedad,
          dia: d, valor: kgDia, pasada: pas, ha_asignada: haDia,
          motivo: `Ajuste manual rendimiento ${pas}ª Pas (${val.toFixed(1)} kg/ha)`,
        },
      });
    }
    closeModal('modal-edit-kgha');
    showToast(`Rendimiento ${pas}ª Pasada guardado: ${fmtNum(val, 2)} kg/ha (${fmtNum(totKg, 1)} kg)`);
    await refreshActiveTab();
  });

  // Controles de mapa KMZ (Por Día vs Por Estado + Satélite)
  ['btn-map-dia', 'btn-map-estado'].forEach((id) => {
    document.getElementById(id).addEventListener('click', (e) => {
      STATE.mapColorMode = e.currentTarget.dataset.mode;
      document.getElementById('btn-map-dia').classList.toggle('active', STATE.mapColorMode === 'dia');
      document.getElementById('btn-map-estado').classList.toggle('active', STATE.mapColorMode === 'estado');
      if (STATE.rutasData) renderRutasMap(STATE.rutasData.valvulas);
    });
  });
  document.getElementById('chk-map-sat').addEventListener('change', (e) => {
    STATE.mapSatVisible = e.target.checked;
    if (STATE.rutasData) renderRutasMap(STATE.rutasData.valvulas);
  });

  // Reload & Live Routes Sync & Exports
  document.getElementById('btn-sync-rutas')?.addEventListener('click', async () => {
    const f = getFilters();
    showToast(`Sincronizando rutas S${f.semana} desde Google Sheets...`);
    await syncRutasLive(f.campana, f.semana, true);
  });
  document.getElementById('f-semana')?.addEventListener('change', () => {
    const f = getFilters();
    syncRutasLive(f.campana, f.semana, false);
  });
  document.getElementById('btn-reload').addEventListener('click', async () => {
    showToast('Actualizando bundle desde datos maestros...');
    try {
      const msg = await invoke('reload_from_rdata');
      showToast(msg);
      await initApp();
    } catch (e) { showToast(`Error: ${e}`); }
  });

  document.getElementById('btn-export-xlsx').addEventListener('click', async () => {
    menuEl.classList.remove('open');
    const path = await invoke('export_ajuste_excel', { filters: getFilters() });
    showToast(`Excel guardado: ${path}`);
  });
  document.getElementById('btn-export-concil').addEventListener('click', async () => {
    const path = await invoke('export_conciliacion_excel', { filters: getFilters() });
    showToast(`Excel conciliación: ${path}`);
  });
  document.getElementById('btn-export-destrabe').addEventListener('click', async () => {
    const path = await invoke('export_destrabe_excel', { filters: getFilters() });
    showToast(`Excel destrabe: ${path}`);
  });
  document.getElementById('btn-png-resumen').addEventListener('click', async () => {
    const canvas = await html2canvas(document.getElementById('tab-resumen'), { scale: 1.5, backgroundColor: '#FFFFFF' });
    const path = await invoke('save_png_downloads', {
      prefix: `Resumen_S${getFilters().semana}`,
      base64Png: canvas.toDataURL('image/png'),
    });
    showToast(`PNG guardado: ${path}`);
  });

  initApp();
});
