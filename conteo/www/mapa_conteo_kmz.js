// ==============================================================================
// MOTOR MAPLIBRE GL JS (SATELITAL KMZ WGS84) — MAPA DE EVALUACIONES DE CONTEO
// 3 modos: Auditoría / Cumplimiento, Por Día (Colores Excel), Mapa de Calor (/pl)
// ==============================================================================

(function() {
  'use strict';

  const BEARING_POLIGONOS = 57;
  const DEFAULT_CENTER = [-79.559, -7.026];
  const DEFAULT_ZOOM = 12.55;

  const SAT_STYLE = {
    version: 8,
    sources: {
      esri: {
        type: 'raster',
        tiles: ['https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}'],
        tileSize: 256,
        attribution: 'Esri World Imagery'
      }
    },
    layers: [{ id: 'bg-raster', type: 'raster', source: 'esri' }]
  };

  const STATUS_META = {
    'ok':            { fill: '#10B981', op: 0.82, label: 'Evaluada a tiempo',        textLight: true  },
    'fuera_fecha':   { fill: '#F59E0B', op: 0.84, label: 'Fuera de fecha / hora',    textLight: false },
    'incompleto':    { fill: '#FB923C', op: 0.84, label: 'Incompleta (< 2 pts)',     textLight: false },
    'faltante':      { fill: '#EF4444', op: 0.84, label: 'Faltante (0% ejecutada)',  textLight: true  },
    'no_prog':       { fill: '#8B5CF6', op: 0.82, label: 'Evaluada (No programada)', textLight: true  },
    'sin_actividad': { fill: '#CBD5E1', op: 0.16, label: 'Sin programación',         textLight: false }
  };

  // Colores oficiales de días del Excel de Programación (Google Drive / OneDrive)
  const DAY_COLORS = {
    'Lunes':     { fill: '#34A853', op: 0.84 },
    'Martes':    { fill: '#FBBC04', op: 0.86 },
    'Miércoles': { fill: '#EA4335', op: 0.84 },
    'Jueves':    { fill: '#4285F4', op: 0.84 },
    'Viernes':   { fill: '#F1F5F9', op: 0.88 },
    'Sábado':    { fill: '#A855F7', op: 0.84 }
  };

  function heatColor(ratio) {
    const r = Math.max(0, Math.min(1, ratio));
    const stops = [
      [0.00, [236, 253, 245]],
      [0.25, [110, 231, 183]],
      [0.50, [253, 224, 71]],
      [0.75, [251, 146, 60]],
      [1.00, [220, 38, 38]]
    ];
    for (let i = 0; i < stops.length - 1; i++) {
      const [t0, c0] = stops[i];
      const [t1, c1] = stops[i + 1];
      if (r >= t0 && r <= t1) {
        const f = (t1 - t0) > 0 ? (r - t0) / (t1 - t0) : 0;
        const R = Math.round(c0[0] + (c1[0] - c0[0]) * f);
        const G = Math.round(c0[1] + (c1[1] - c0[1]) * f);
        const B = Math.round(c0[2] + (c1[2] - c0[2]) * f);
        return `rgb(${R}, ${G}, ${B})`;
      }
    }
    return 'rgb(220, 38, 38)';
  }

  let map = null;
  let mountedContainer = null;
  let mapReady = false;
  let geoPromise = null;
  let baseGeojson = null;
  let modulosGeojson = null;
  let labelsGeojson = null;
  let modMarkers = [];
  let showModulos = true;
  let hoverIdx = null;
  let lastPayload = null;
  let lastFilterSig = '';
  let evalMap = new Map();

  function loadGeoAssets() {
    if (!geoPromise) {
      geoPromise = Promise.all([
        fetch('kmz_wgs84.geojson').then(r => r.json()),
        fetch('kmz_modulos.geojson').then(r => r.json()).catch(() => null),
        fetch('kmz_modulos_labels.geojson').then(r => r.json()).catch(() => null)
      ]).then(([gj, modGj, lblGj]) => {
        baseGeojson = gj;
        modulosGeojson = modGj;
        labelsGeojson = lblGj;
        return { gj, modGj, lblGj };
      });
    }
    return geoPromise;
  }

  function buildEvalMap(rows) {
    evalMap.clear();
    if (!rows) return;
    if (Array.isArray(rows)) {
      for (let i = 0; i < rows.length; i++) {
        const d = rows[i];
        if (!d) continue;
        if (d.id) evalMap.set(String(d.id).trim().toUpperCase(), d);
        if (d.codigo_norm) evalMap.set(String(d.codigo_norm).trim().toUpperCase(), d);
      }
    } else if (typeof rows === 'object' && Array.isArray(rows.id)) {
      const keys = Object.keys(rows);
      const n = rows.id.length;
      for (let i = 0; i < n; i++) {
        const item = {};
        for (let k = 0; k < keys.length; k++) item[keys[k]] = rows[keys[k]][i];
        if (item.id) evalMap.set(String(item.id).trim().toUpperCase(), item);
        if (item.codigo_norm) evalMap.set(String(item.codigo_norm).trim().toUpperCase(), item);
      }
    }
  }

  function buildTooltipHtml(props, eData, mode, metricLabel) {
    const code = props.codigo_norm || '';
    const variedad = props.Variedad || '';
    const modulo = props.Modulo || '';
    const turno = props.Turno || '';
    const area = props.Area_Ha != null ? Number(props.Area_Ha).toFixed(2) : '—';

    const st = eData ? (eData.estado || 'sin_actividad') : 'sin_actividad';
    const meta = STATUS_META[st] || STATUS_META.sin_actividad;
    const badgeBg = st === 'sin_actividad' ? 'rgba(148,163,184,0.22)' : meta.fill;
    const badgeTxt = (st === 'fuera_fecha' || st === 'incompleto') ? '#0F172A' : '#FFFFFF';

    let body = '';
    if (eData && (Number(eData.n_puntos) > 0 || st !== 'sin_actividad')) {
      const pts = Number(eData.n_puntos) || 0;
      const plantas = Number(eData.plantas_eval) || 0;
      const evals = eData.evaluadores || eData.trabajador_prog || 'Sin asignar';
      const dia = eData.dia_principal || '—';
      const labores = eData.labores || '—';
      body += `<div class="ek-tt-row"><span>Estado:</span><span class="ek-tt-pill" style="background:${badgeBg}; color:${badgeTxt};">${meta.label}</span></div>`;
      body += `<div class="ek-tt-row"><span>Día / Labor:</span><b>${dia} • ${labores}</b></div>`;
      body += `<div class="ek-tt-row"><span>Evaluador:</span><b class="ek-tt-trunc">${evals}</b></div>`;
      body += `<div class="ek-tt-row"><span>Puntos / Plantas:</span><b>${pts} pts · ${plantas.toLocaleString('es-PE')} pl.</b></div>`;
      if (mode === 'calor' && pts > 0 && !isNaN(Number(eData.metrica_val))) {
        const isCount = (metricLabel === 'Plantas' || metricLabel === 'Plantas Evaluadas' || metricLabel === 'N° Puntos' || metricLabel === 'N° Puntos Evaluados');
        const unitTt = isCount ? '' : ' /pl';
        body += `<div class="ek-tt-row"><span>${metricLabel}:</span><b style="color:#047857;">${Number(eData.metrica_val).toFixed(2)}${unitTt}</b></div>`;
      }
      if (pts > 0) {
        body += `<div class="ek-tt-metrics">
          <div><span>Órg/pl</span><b>${Number(eData.prom_total_organos || 0).toFixed(1)}</b></div>
          <div><span>Botón/pl</span><b>${Number(eData.prom_boton || 0).toFixed(1)}</b></div>
          <div><span>Flor/pl</span><b>${Number(eData.prom_flor || 0).toFixed(1)}</b></div>
          <div><span>Madura/pl</span><b>${Number(eData.prom_madura || 0).toFixed(1)}</b></div>
        </div>`;
      }
    } else {
      body = `<div class="ek-tt-empty">Sin programación ni evaluación registrada con los filtros actuales</div>`;
    }

    return `
      <div class="ek-tt-head">
        <strong>${code}</strong>
        <span>${variedad}</span>
      </div>
      <div class="ek-tt-sub">Módulo ${modulo} • Turno ${turno} • ${area} ha</div>
      ${body}
      <div class="ek-tt-hint">Clic en la válvula para ver detalle y tendencia</div>
    `;
  }

  function renderLegend(mode, metricLabel, maxVal) {
    const legEl = document.getElementById('conteo-mapa-legend');
    if (!legEl) return;

    if (mode === 'dia') {
      const items = Object.keys(DAY_COLORS).map(d => {
        const brd = d === 'Viernes' ? 'border:1px solid #64748B;' : '';
        return `<span class="ek-legend-item"><span class="ek-legend-swatch" style="background:${DAY_COLORS[d].fill}; ${brd}"></span>${d}</span>`;
      }).join('');
      legEl.innerHTML = items +
        `<span class="ek-legend-item"><span class="ek-legend-swatch" style="background:#CBD5E1; opacity:0.45; border:1px solid #94A3B8;"></span>Sin registro</span>`;
      return;
    }

    if (mode === 'calor') {
      const maxStr = Number(maxVal || 0).toLocaleString('es-PE', { maximumFractionDigits: 1 });
      const unitLbl = (metricLabel === 'Plantas' || metricLabel === 'Plantas Evaluadas' || metricLabel === 'N° Puntos' || metricLabel === 'N° Puntos Evaluados') ? '' : ' (org/pl)';
      legEl.innerHTML = `
        <span class="ek-legend-item" style="font-weight:600; color:#0F172A;">${metricLabel}${unitLbl}:</span>
        <span class="ek-legend-item">0</span>
        <span class="ek-heat-gradient-bar"></span>
        <span class="ek-legend-item" style="font-weight:700; font-variant-numeric:tabular-nums;">${maxStr}+</span>
        <span class="ek-legend-item" style="margin-left:8px;"><span class="ek-legend-swatch" style="background:#CBD5E1; opacity:0.4; border:1px solid #94A3B8;"></span>Sin evaluación</span>
      `;
      return;
    }

    const order = ['ok', 'fuera_fecha', 'incompleto', 'faltante', 'no_prog', 'sin_actividad'];
    legEl.innerHTML = order.map(k => {
      const m = STATUS_META[k];
      const brd = k === 'sin_actividad' ? 'border:1px solid #94A3B8; opacity:0.5;' : '';
      return `<span class="ek-legend-item"><span class="ek-legend-swatch" style="background:${m.fill}; ${brd}"></span>${m.label}</span>`;
    }).join('');
  }

  function fitFilteredBounds(filteredSet) {
    if (!map || !baseGeojson || !filteredSet || filteredSet.size === 0) return;
    let minLng = Infinity, minLat = Infinity, maxLng = -Infinity, maxLat = -Infinity;
    for (let i = 0; i < baseGeojson.features.length; i++) {
      const f = baseGeojson.features[i];
      if (!f.properties || !f.properties.es_valvula || !f.geometry) continue;
      const cn = String(f.properties.codigo_norm || '').trim().toUpperCase();
      if (!filteredSet.has(cn)) continue;
      const coords = f.geometry.type === 'Polygon' ? f.geometry.coordinates[0]
                   : (f.geometry.type === 'MultiPolygon' ? f.geometry.coordinates[0][0] : null);
      if (!coords) continue;
      for (let k = 0; k < coords.length; k++) {
        const pt = coords[k];
        if (pt[0] < minLng) minLng = pt[0];
        if (pt[0] > maxLng) maxLng = pt[0];
        if (pt[1] < minLat) minLat = pt[1];
        if (pt[1] > maxLat) maxLat = pt[1];
      }
    }
    if (minLng < Infinity) {
      map.fitBounds([[minLng, minLat], [maxLng, maxLat]], {
        padding: 48,
        bearing: map.getBearing(),
        maxZoom: 15.2,
        duration: 200
      });
    }
  }

  function applyPayload(payload) {
    if (!map || !mapReady || !baseGeojson || !payload) return;
    const mode = payload.modo || 'auditoria';
    const metricLabel = payload.metrica_label || 'Órganos Totales';
    const maxVal = Number(payload.max_val) > 0 ? Number(payload.max_val) : 1;

    buildEvalMap(payload.valvulas);

    const fIds = Array.isArray(payload.ids_filtrados) ? payload.ids_filtrados : [];
    const filteredSet = fIds.length > 0 ? new Set(fIds.map(x => String(x).trim().toUpperCase())) : null;
    const filterSig = fIds.length > 0 ? fIds.slice(0, 50).join('|') + '#' + fIds.length : '';

    for (let i = 0; i < baseGeojson.features.length; i++) {
      const f = baseGeojson.features[i];
      const p = f.properties || {};
      const cn = String(p.codigo_norm || '').trim().toUpperCase();
      const isValve = p.es_valvula === true;
      const eData = isValve ? evalMap.get(cn) : null;
      const dimmed = filteredSet !== null && !filteredSet.has(cn);

      let fill = '#CBD5E1';
      let op = 0.15;

      if (isValve && !dimmed && eData) {
        if (mode === 'dia') {
          const dk = eData.dia_principal || '';
          if (dk && DAY_COLORS[dk]) {
            fill = DAY_COLORS[dk].fill;
            op = DAY_COLORS[dk].op;
          } else {
            fill = '#CBD5E1';
            op = 0.22;
          }
        } else if (mode === 'calor') {
          const val = Number(eData.metrica_val);
          const pts = Number(eData.n_puntos) || 0;
          if (pts > 0 && !isNaN(val)) {
            const ratio = maxVal > 0 ? Math.min(1, Math.max(0, val / maxVal)) : 0;
            fill = heatColor(ratio);
            op = 0.85;
          } else {
            fill = '#CBD5E1';
            op = 0.18;
          }
        } else {
          const st = eData.estado || 'sin_actividad';
          const meta = STATUS_META[st] || STATUS_META.sin_actividad;
          fill = meta.fill;
          op = meta.op;
        }
      } else if (isValve && dimmed) {
        fill = '#CBD5E1';
        op = 0.12;
      }

      p._fill = fill;
      p._op = op;
      p._html = isValve ? buildTooltipHtml(p, eData, mode, metricLabel) : `<div class="ek-tt-head"><strong>${cn}</strong></div>`;
    }

    if (filterSig !== lastFilterSig) {
      lastFilterSig = filterSig;
      if (filteredSet && filteredSet.size > 0) {
        fitFilteredBounds(filteredSet);
      } else {
        map.easeTo({ center: DEFAULT_CENTER, zoom: DEFAULT_ZOOM, bearing: map.getBearing(), duration: 200 });
      }
    }

    const src = map.getSource('conteo-kmz');
    if (src) src.setData(baseGeojson);
    renderLegend(mode, metricLabel, maxVal);
  }

  function clearModMarkers() {
    for (let i = 0; i < modMarkers.length; i++) {
      try { modMarkers[i].remove(); } catch (e) {}
    }
    modMarkers = [];
  }

  function initMap() {
    const container = document.getElementById('conteo-maplibre-el');
    if (!container || typeof maplibregl === 'undefined') return;

    if (map && mountedContainer === container) {
      map.resize();
      if (mapReady && baseGeojson && lastPayload) applyPayload(lastPayload);
      return;
    }

    if (map) {
      clearModMarkers();
      try { map.remove(); } catch (e) {}
      map = null;
      mapReady = false;
      hoverIdx = null;
    }

    mountedContainer = container;
    map = new maplibregl.Map({
      container: container,
      style: SAT_STYLE,
      center: DEFAULT_CENTER,
      zoom: DEFAULT_ZOOM,
      bearing: BEARING_POLIGONOS,
      pitch: 0,
      attributionControl: false
    });

    map.addControl(new maplibregl.NavigationControl({ showCompass: true, visualizePitch: false }), 'top-left');
    map.on('rotate', function() { syncBearingInput(map.getBearing()); });

    map.on('load', function() {
      syncBearingInput(BEARING_POLIGONOS);
      loadGeoAssets().then(({ gj, modGj, lblGj }) => {
        if (!map || mountedContainer !== container) return;
        mapReady = true;

        map.addSource('conteo-kmz', { type: 'geojson', data: gj, promoteId: 'idx' });
        map.addLayer({
          id: 'conteo-kmz-fill',
          type: 'fill',
          source: 'conteo-kmz',
          paint: {
            'fill-color': ['coalesce', ['get', '_fill'], '#CBD5E1'],
            'fill-opacity': ['coalesce', ['get', '_op'], 0.16]
          }
        });
        map.addLayer({
          id: 'conteo-kmz-line',
          type: 'line',
          source: 'conteo-kmz',
          paint: {
            'line-color': ['case', ['boolean', ['feature-state', 'hover'], false], '#0F172A', 'rgba(255,255,255,0.82)'],
            'line-width': ['case', ['boolean', ['feature-state', 'hover'], false], 2.4, 0.75]
          }
        });

        if (modGj) {
          map.addSource('conteo-modulos', { type: 'geojson', data: modGj });
          // Sombreado suave por módulo debajo de las válvulas
          map.addLayer({
            id: 'conteo-modulos-fill',
            type: 'fill',
            source: 'conteo-modulos',
            layout: { visibility: showModulos ? 'visible' : 'none' },
            paint: {
              'fill-color': ['coalesce', ['get', 'mod_color'], '#FFFFFF'],
              'fill-opacity': 0.16
            }
          }, 'conteo-kmz-fill');
          // Borde perimetral nítido por módulo sobre las válvulas
          map.addLayer({
            id: 'conteo-modulos-line',
            type: 'line',
            source: 'conteo-modulos',
            layout: { visibility: showModulos ? 'visible' : 'none' },
            paint: { 'line-color': '#0F172A', 'line-width': 2.4, 'line-opacity': 0.85 }
          });
          map.addLayer({
            id: 'conteo-modulos-line-inner',
            type: 'line',
            source: 'conteo-modulos',
            layout: { visibility: showModulos ? 'visible' : 'none' },
            paint: { 'line-color': '#FFFFFF', 'line-width': 1.0, 'line-opacity': 0.9, 'line-dasharray': [3, 2] }
          });
        }

        if (lblGj && lblGj.features) {
          clearModMarkers();
          lblGj.features.forEach(f => {
            if (!f.geometry || f.geometry.type !== 'Point') return;
            const el = document.createElement('div');
            el.textContent = f.properties.label || ('M' + f.properties.Modulo);
            el.className = 'ek-kmz-mod-label';
            el.style.display = showModulos ? 'block' : 'none';
            modMarkers.push(new maplibregl.Marker({ element: el, anchor: 'center' }).setLngLat(f.geometry.coordinates).addTo(map));
          });
        }

        if (lastPayload) applyPayload(lastPayload);
      });
    });

    map.on('mousemove', 'conteo-kmz-fill', function(e) {
      if (!e.features || !e.features.length) return;
      const f = e.features[0];
      if (f.properties.es_valvula !== true) {
        map.getCanvas().style.cursor = '';
        const tip0 = document.getElementById('conteo-mapa-tooltip');
        if (tip0) tip0.style.display = 'none';
        return;
      }
      map.getCanvas().style.cursor = 'pointer';
      const idx = f.properties.idx;
      if (hoverIdx !== null && hoverIdx !== idx) {
        map.setFeatureState({ source: 'conteo-kmz', id: hoverIdx }, { hover: false });
      }
      hoverIdx = idx;
      map.setFeatureState({ source: 'conteo-kmz', id: idx }, { hover: true });

      const tip = document.getElementById('conteo-mapa-tooltip');
      if (tip) {
        tip.innerHTML = f.properties._html || f.properties.codigo_norm;
        tip.style.display = 'block';
        const rect = container.getBoundingClientRect();
        const tipW = tip.offsetWidth || 255;
        const tipH = tip.offsetHeight || 160;
        let left = e.point.x + 14;
        let top = e.point.y - 12;
        if (left + tipW > rect.width - 10) left = Math.max(8, e.point.x - tipW - 14);
        if (top + tipH > rect.height - 10) top = Math.max(8, rect.height - tipH - 10);
        if (top < 8) top = 8;
        tip.style.left = left + 'px';
        tip.style.top = top + 'px';
      }
    });

    map.on('mouseleave', 'conteo-kmz-fill', function() {
      map.getCanvas().style.cursor = '';
      if (hoverIdx !== null) {
        map.setFeatureState({ source: 'conteo-kmz', id: hoverIdx }, { hover: false });
        hoverIdx = null;
      }
      const tip = document.getElementById('conteo-mapa-tooltip');
      if (tip) tip.style.display = 'none';
    });

    map.on('click', 'conteo-kmz-fill', function(e) {
      if (!e.features || !e.features.length) return;
      const p = e.features[0].properties || {};
      if (p.es_valvula !== true) return;
      const cn = String(p.codigo_norm || '').trim().toUpperCase();
      const valMatch = cn.match(/-V(\d+)$/);
      const valvNum = valMatch ? valMatch[1] : '';
      if (window.Shiny) {
        Shiny.setInputValue('mapa_valvula_click', {
          id: cn,
          codigo: cn,
          modulo_sub: String(p.Modulo || ''),
          turno: String(p.Turno || ''),
          valvula: valvNum,
          variedad: String(p.Variedad || ''),
          area: p.Area_Ha != null ? Number(p.Area_Ha).toFixed(2) : '—',
          _ts: Date.now()
        }, { priority: 'event' });
      }
    });
  }

  function syncBearingInput(deg) {
    const norm = ((Math.round(deg) % 360) + 360) % 360;
    const inp = document.getElementById('conteo-ml-deg-input');
    if (inp && document.activeElement !== inp) inp.value = norm;
  }

  window.conteoKmzSetBearing = function(deg) {
    if (!map) return;
    const val = Number(deg);
    if (!isFinite(val)) return;
    map.easeTo({ bearing: val, duration: 220 });
    syncBearingInput(val);
  };

  window.conteoKmzStepBearing = function(delta) {
    if (!map) return;
    const next = Math.round(map.getBearing() + delta);
    map.easeTo({ bearing: next, duration: 180 });
    syncBearingInput(next);
  };

  window.conteoKmzRecenter = function() {
    if (!map) return;
    map.easeTo({ center: DEFAULT_CENTER, zoom: DEFAULT_ZOOM, bearing: BEARING_POLIGONOS, duration: 380 });
    syncBearingInput(BEARING_POLIGONOS);
  };

  window.conteoKmzToggleMods = function() {
    showModulos = !showModulos;
    const vis = showModulos ? 'visible' : 'none';
    ['conteo-modulos-fill', 'conteo-modulos-line', 'conteo-modulos-line-inner'].forEach(function(id) {
      if (map && map.getLayer(id)) map.setLayoutProperty(id, 'visibility', vis);
    });
    for (let i = 0; i < modMarkers.length; i++) {
      modMarkers[i].getElement().style.display = showModulos ? 'block' : 'none';
    }
    const btn = document.getElementById('btn_conteo_mapa_mods');
    if (btn) btn.classList.toggle('is-active', showModulos);
  };

  window.conteoKmzFullscreen = function() {
    const wrap = document.getElementById('conteo-mapa-wrapper');
    if (!wrap) return;
    if (!document.fullscreenElement) {
      if (wrap.requestFullscreen) wrap.requestFullscreen();
    } else {
      if (document.exitFullscreen) document.exitFullscreen();
    }
  };

  function ensureMounted() {
    const el = document.getElementById('conteo-maplibre-el');
    if (el && (!map || mountedContainer !== el)) {
      initMap();
    } else if (el && map && mapReady && baseGeojson && lastPayload) {
      applyPayload(lastPayload);
    }
  }

  document.addEventListener('fullscreenchange', function() {
    const btnFs = document.getElementById('btn_conteo_mapa_fs');
    if (btnFs) btnFs.textContent = document.fullscreenElement ? 'Salir' : 'Pantalla completa';
    setTimeout(function() { if (map) map.resize(); }, 120);
  });

  // Auto-montar cada vez que Shiny inserte o actualice #conteo-maplibre-el en el DOM
  const domObs = new MutationObserver(function() {
    const el = document.getElementById('conteo-maplibre-el');
    if (el && (!map || mountedContainer !== el)) {
      setTimeout(ensureMounted, 30);
    }
  });
  document.addEventListener('DOMContentLoaded', function() {
    domObs.observe(document.body, { childList: true, subtree: true });
    setTimeout(ensureMounted, 80);
  });
  if (document.body) {
    domObs.observe(document.body, { childList: true, subtree: true });
  }

  if (window.Shiny) {
    Shiny.addCustomMessageHandler('actualizar_mapa_conteo', function(payload) {
      lastPayload = payload;
      const el = document.getElementById('conteo-maplibre-el');
      if (el && map && mountedContainer === el && mapReady && baseGeojson) {
        applyPayload(payload);
      } else {
        ensureMounted();
        setTimeout(ensureMounted, 100);
      }
    });
  }
})();
