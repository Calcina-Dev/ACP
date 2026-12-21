// ==============================================================================
// MOTOR CANVAS 2D — MAPA DE EVALUACIONES DE CONTEO (ACP • EMIL KOWALSKI)
// Soporta 3 modos: Auditoría / Cumplimiento, Día Asignado, Mapa de Calor Fenológico
// ==============================================================================

(function() {
  'use strict';

  let VALVES_DATA = [];
  let EVAL_MAP = new Map();
  let LAST_PAYLOAD = null;

  let canvas = null, ctx = null, wrapper = null, tooltip = null;
  let scale = 1, panX = 0, panY = 0;
  let isPanning = false, dragMoved = false;
  let downX = 0, downY = 0, startX = 0, startY = 0;
  let hoveredValve = null;
  let selectedValveId = null;
  let filteredIds = null;
  let currentMode = 'auditoria';
  let currentMetricLabel = 'Botones Florales';
  let currentMaxVal = 1;
  let hasInitialCentered = false;
  let lastFilterSig = null;

  // Paletas consistentes con el sistema de diseño ACP / Emil Kowalski
  const STATUS_META = {
    'ok':           { fill: '#10B981', stroke: '#047857', label: 'Evaluada a tiempo',       textLight: true  },
    'fuera_fecha':  { fill: '#F59E0B', stroke: '#B45309', label: 'Fuera de fecha / hora',   textLight: false },
    'incompleto':   { fill: '#FB923C', stroke: '#C2410C', label: 'Incompleta (< 2 pts)',     textLight: false },
    'faltante':     { fill: '#EF4444', stroke: '#B91C1C', label: 'Faltante (0% ejecutada)', textLight: true  },
    'no_prog':      { fill: '#8B5CF6', stroke: '#5B21B6', label: 'Evaluada (No programada)', textLight: true  },
    'sin_actividad':{ fill: '#FFFFFF', stroke: '#CBD5E1', label: 'Sin programación',         textLight: false }
  };

  // Colores oficiales de días del Excel de Programación (Google Drive / OneDrive)
  const DAY_COLORS = {
    'Lunes':     { fill: '#34A853', stroke: '#1E7E34' },
    'Martes':    { fill: '#FBBC04', stroke: '#B45309' },
    'Miércoles': { fill: '#EA4335', stroke: '#B91C1C' },
    'Jueves':    { fill: '#4285F4', stroke: '#1D4ED8' },
    'Viernes':   { fill: '#94A3B8', stroke: '#475569' },
    'Sábado':    { fill: '#A855F7', stroke: '#7E22CE' }
  };

  // Gradiente perceptual para mapa de calor fenológico
  function heatColor(ratio) {
    const r = Math.max(0, Math.min(1, ratio));
    const stops = [
      [0.00, [236, 253, 245]], // #ECFDF5
      [0.25, [110, 231, 183]], // #6EE7B7
      [0.50, [253, 224, 71]],  // #FDE047
      [0.75, [251, 146, 60]],  // #FB923C
      [1.00, [220, 38, 38]]    // #DC2626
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

  function parseValvesCatalog() {
    if (typeof window.CONTEO_VALVES_MAPA !== 'undefined' && Array.isArray(window.CONTEO_VALVES_MAPA)) {
      VALVES_DATA = window.CONTEO_VALVES_MAPA;
      for (let i = 0; i < VALVES_DATA.length; i++) {
        const v = VALVES_DATA[i];
        if (!v._parsedPts) {
          if (v.poligono_rel && typeof v.poligono_rel === 'string' && v.poligono_rel.startsWith('[')) {
            try { v.pts = JSON.parse(v.poligono_rel); } catch (e) { v.pts = null; }
          } else {
            v.pts = null;
          }
          v._parsedPts = true;
        }
      }
    }
  }

  function buildEvalMap(rows) {
    EVAL_MAP.clear();
    if (!rows) return;
    if (Array.isArray(rows)) {
      for (let i = 0; i < rows.length; i++) {
        const d = rows[i];
        if (!d) continue;
        if (d.id) EVAL_MAP.set(String(d.id).trim().toUpperCase(), d);
        if (d.codigo_norm) EVAL_MAP.set(String(d.codigo_norm).trim().toUpperCase(), d);
      }
    } else if (typeof rows === 'object' && Array.isArray(rows.id)) {
      const keys = Object.keys(rows);
      const n = rows.id.length;
      for (let i = 0; i < n; i++) {
        const item = {};
        for (let k = 0; k < keys.length; k++) item[keys[k]] = rows[keys[k]][i];
        if (item.id) EVAL_MAP.set(String(item.id).trim().toUpperCase(), item);
        if (item.codigo_norm) EVAL_MAP.set(String(item.codigo_norm).trim().toUpperCase(), item);
      }
    }
  }

  function getEvalForValve(v) {
    const vid = String(v.id || '').trim().toUpperCase();
    const vcode = String(v.codigo_norm || v.codigo || '').trim().toUpperCase();
    return EVAL_MAP.get(vid) || (vcode ? EVAL_MAP.get(vcode) : null);
  }

  function isPointInValve(wx, wy, v) {
    if (wx < v.x || wx > (v.x + v.w) || wy < v.y || wy > (v.y + v.h)) return false;
    if (!v.pts || v.pts.length < 3) return true;
    let inside = false;
    const n = v.pts.length;
    for (let i = 0, j = n - 1; i < n; j = i++) {
      const xi = v.x + v.pts[i][0] * v.w, yi = v.y + v.pts[i][1] * v.h;
      const xj = v.x + v.pts[j][0] * v.w, yj = v.y + v.pts[j][1] * v.h;
      const intersect = ((yi > wy) !== (yj > wy)) && (wx < (xj - xi) * (wy - yi) / (yj - yi) + xi);
      if (intersect) inside = !inside;
    }
    return inside;
  }

  function findValveAt(wx, wy) {
    for (let i = 0; i < VALVES_DATA.length; i++) {
      if (isPointInValve(wx, wy, VALVES_DATA[i])) return VALVES_DATA[i];
    }
    return null;
  }

  function getValveVisual(v, eData) {
    if (!eData) {
      return { fill: '#FFFFFF', stroke: '#CBD5E1', statusKey: 'sin_actividad' };
    }
    if (currentMode === 'dia') {
      const diaKey = eData.dia_principal || '';
      if (diaKey && DAY_COLORS[diaKey]) {
        return { fill: DAY_COLORS[diaKey].fill, stroke: DAY_COLORS[diaKey].stroke, statusKey: diaKey };
      }
      return { fill: '#F1F5F9', stroke: '#CBD5E1', statusKey: 'sin_dia' };
    }
    if (currentMode === 'calor') {
      const val = Number(eData.metrica_val);
      const pts = Number(eData.n_puntos) || 0;
      if (pts <= 0 || isNaN(val)) {
        return { fill: '#F8FAFC', stroke: '#CBD5E1', statusKey: 'sin_dato' };
      }
      const ratio = currentMaxVal > 0 ? Math.min(1, Math.max(0, val / currentMaxVal)) : 0;
      return { fill: heatColor(ratio), stroke: '#334155', statusKey: 'calor' };
    }
    // Modo auditoria (default)
    const st = eData.estado || 'sin_actividad';
    const meta = STATUS_META[st] || STATUS_META.sin_actividad;
    return { fill: meta.fill, stroke: meta.stroke, statusKey: st };
  }

  function renderLegend() {
    const legEl = document.getElementById('conteo-mapa-legend');
    if (!legEl) return;

    if (currentMode === 'dia') {
      const items = Object.keys(DAY_COLORS).map(d =>
        `<span class="ek-legend-item"><span class="ek-legend-swatch" style="background:${DAY_COLORS[d].fill};"></span>${d}</span>`
      ).join('');
      legEl.innerHTML = items +
        `<span class="ek-legend-item"><span class="ek-legend-swatch" style="background:#FFFFFF; border:1px solid #CBD5E1;"></span>Sin registro</span>`;
      return;
    }

    if (currentMode === 'calor') {
      const maxStr = Number(currentMaxVal || 0).toLocaleString('es-PE', { maximumFractionDigits: 1 });
      const unitLbl = (currentMetricLabel === 'Plantas' || currentMetricLabel === 'Plantas Evaluadas' || currentMetricLabel === 'N° Puntos' || currentMetricLabel === 'N° Puntos Evaluados') ? '' : ' (org/pl)';
      legEl.innerHTML = `
        <span class="ek-legend-item" style="font-weight:600; color:#0F172A;">${currentMetricLabel}${unitLbl}:</span>
        <span class="ek-legend-item">0</span>
        <span class="ek-heat-gradient-bar"></span>
        <span class="ek-legend-item" style="font-weight:700; font-variant-numeric:tabular-nums;">${maxStr}+</span>
        <span class="ek-legend-item" style="margin-left:8px;"><span class="ek-legend-swatch" style="background:#F8FAFC; border:1px solid #CBD5E1;"></span>Sin evaluación</span>
      `;
      return;
    }

    const order = ['ok', 'fuera_fecha', 'incompleto', 'faltante', 'no_prog', 'sin_actividad'];
    legEl.innerHTML = order.map(k => {
      const m = STATUS_META[k];
      const brd = k === 'sin_actividad' ? 'border:1px solid #CBD5E1;' : '';
      return `<span class="ek-legend-item"><span class="ek-legend-swatch" style="background:${m.fill}; ${brd}"></span>${m.label}</span>`;
    }).join('');
  }

  function resetView() {
    if (!wrapper || !canvas || VALVES_DATA.length === 0) return;
    const rect = wrapper.getBoundingClientRect();
    const effectiveW = rect.width > 0 ? rect.width : (wrapper.offsetWidth || 1200);
    const effectiveH = rect.height > 0 ? rect.height : (wrapper.offsetHeight || 620);
    const padding = 36;

    let target = VALVES_DATA;
    if (filteredIds && filteredIds.size > 0) {
      const sub = VALVES_DATA.filter(v => {
        const vid = String(v.id || '').trim().toUpperCase();
        const vcode = String(v.codigo_norm || v.codigo || '').trim().toUpperCase();
        return filteredIds.has(vid) || (vcode && filteredIds.has(vcode));
      });
      if (sub.length > 0) target = sub;
    }

    let bMinX = Infinity, bMaxX = -Infinity, bMinY = Infinity, bMaxY = -Infinity;
    for (let i = 0; i < target.length; i++) {
      const v = target[i];
      if (v.x < bMinX) bMinX = v.x;
      if ((v.x + v.w) > bMaxX) bMaxX = v.x + v.w;
      if (v.y < bMinY) bMinY = v.y;
      if ((v.y + v.h) > bMaxY) bMaxY = v.y + v.h;
    }
    if (bMinX === Infinity) return;

    const boxW = Math.max(10, bMaxX - bMinX);
    const boxH = Math.max(10, bMaxY - bMinY);
    const cX = (bMinX + bMaxX) / 2;
    const cY = (bMinY + bMaxY) / 2;

    const availW = Math.max(60, effectiveW - padding * 2);
    const availH = Math.max(60, effectiveH - padding * 2);
    const fitScale = Math.min(availW / boxW, availH / boxH);

    const isFullFarm = target.length >= VALVES_DATA.length - 10;
    scale = isFullFarm
      ? Math.min(Math.max(fitScale, 0.05), 1.2)
      : Math.min(Math.max(fitScale, 0.08), 2.1);

    panX = (effectiveW / 2) - cX * scale;
    panY = (effectiveH / 2) - cY * scale;
    render();
  }

  function resizeCanvas() {
    if (!wrapper || !canvas) return;
    const rect = wrapper.getBoundingClientRect();
    const dpr = window.devicePixelRatio || 1;
    const effectiveW = rect.width > 0 ? rect.width : (wrapper.offsetWidth || 1200);
    const effectiveH = rect.height > 0 ? rect.height : (wrapper.offsetHeight || 620);
    if (effectiveW < 10 || effectiveH < 10) return;
    canvas.width = Math.round(effectiveW * dpr);
    canvas.height = Math.round(effectiveH * dpr);
    render();
  }

  function render() {
    if (!ctx || !canvas || VALVES_DATA.length === 0) return;
    const dpr = window.devicePixelRatio || 1;
    const w = canvas.width / dpr;
    const h = canvas.height / dpr;

    ctx.save();
    ctx.scale(dpr, dpr);
    ctx.fillStyle = '#F8FAFC';
    ctx.fillRect(0, 0, w, h);

    // Sutil grilla de fondo tipo plano técnico
    ctx.save();
    ctx.translate(panX, panY);
    ctx.scale(scale, scale);

    const viewLeft   = -panX / scale;
    const viewTop    = -panY / scale;
    const viewRight  = (w - panX) / scale;
    const viewBottom = (h - panY) / scale;

    for (let i = 0; i < VALVES_DATA.length; i++) {
      const v = VALVES_DATA[i];
      if ((v.x + v.w) < viewLeft || v.x > viewRight || (v.y + v.h) < viewTop || v.y > viewBottom) {
        continue;
      }

      const vid = String(v.id || '').trim().toUpperCase();
      const vcode = String(v.codigo_norm || v.codigo || '').trim().toUpperCase();
      const isFiltered = (filteredIds === null || filteredIds.has(vid) || (vcode && filteredIds.has(vcode)));
      const eData = getEvalForValve(v);
      const vis = getValveVisual(v, eData);
      const isHovered = hoveredValve && hoveredValve.id === v.id;
      const isSelected = selectedValveId && selectedValveId === v.id;

      ctx.globalAlpha = isFiltered ? 1.0 : 0.14;
      const hasPoly = (v.pts && v.pts.length >= 3);

      if (hasPoly) {
        ctx.beginPath();
        ctx.moveTo(v.x + v.pts[0][0] * v.w, v.y + v.pts[0][1] * v.h);
        for (let p = 1; p < v.pts.length; p++) {
          ctx.lineTo(v.x + v.pts[p][0] * v.w, v.y + v.pts[p][1] * v.h);
        }
        ctx.closePath();
        ctx.fillStyle = vis.fill;
        ctx.fill();
        ctx.strokeStyle = isSelected ? '#0284C7' : (isHovered ? '#0F172A' : (isFiltered ? '#1E293B' : 'rgba(15,23,42,0.22)'));
        ctx.lineWidth = isSelected ? Math.max(3.2 / scale, 2.2) : (isHovered ? Math.max(2.4 / scale, 1.8) : Math.max(1.1 / scale, 0.75));
        ctx.stroke();
      } else {
        ctx.fillStyle = vis.fill;
        ctx.fillRect(v.x, v.y, v.w, v.h);
        ctx.strokeStyle = isSelected ? '#0284C7' : (isHovered ? '#0F172A' : (isFiltered ? '#1E293B' : 'rgba(15,23,42,0.22)'));
        ctx.lineWidth = isSelected ? Math.max(3.2 / scale, 2.2) : (isHovered ? Math.max(2.4 / scale, 1.8) : Math.max(1.1 / scale, 0.75));
        ctx.strokeRect(v.x, v.y, v.w, v.h);
      }

      // Muesca superior de válvula
      const isTriangle = hasPoly && v.pts.length === 3;
      const isSlopedTop = hasPoly && !isTriangle && (v.pts.some(p => p[0] < 0.20 && p[1] > 0.40) || (v.pts[0][0] < 0.05 && v.pts[0][1] > 0.40));
      if (!isSlopedTop && !isTriangle) {
        const notchW = v.w * 0.22;
        const notchH = Math.max(v.h * 0.08, 4);
        ctx.fillStyle = isFiltered ? '#0F172A' : 'rgba(15,23,42,0.2)';
        ctx.fillRect(v.x + (v.w - notchW) / 2, v.y - notchH, notchW, notchH);
      }

      // Textos internos de la válvula
      if (scale > 0.12 && v.w >= 18) {
        ctx.save();
        ctx.textAlign = 'center';
        ctx.textBaseline = 'middle';
        ctx.strokeStyle = 'rgba(255, 255, 255, 0.92)';
        ctx.fillStyle = '#0F172A';
        ctx.lineJoin = 'round';

        const cx = isTriangle ? (v.x + v.w * 0.68) : (v.x + v.w * (isSlopedTop ? 0.60 : 0.50));
        const maxTextW = v.w * (isTriangle ? 0.58 : 0.88);
        const ry1 = isTriangle ? 0.58 : (isSlopedTop ? (v.pts[0][1] < 0.80 ? 0.42 : 0.36) : 0.27);
        const ry2 = isTriangle ? 0.74 : (isSlopedTop ? (v.pts[0][1] < 0.80 ? 0.64 : 0.60) : 0.55);
        const ry3 = isTriangle ? 0.88 : (isSlopedTop ? (v.pts[0][1] < 0.80 ? 0.85 : 0.83) : 0.81);

        if (scale > 0.20) {
          let fSizeCode = Math.min(18, Math.max(8, Math.floor(v.w * 0.13)));
          if (v.w < 90) fSizeCode = Math.min(10.5, fSizeCode);
          ctx.font = '700 ' + fSizeCode + 'px Inter, -apple-system, sans-serif';
          let codeW = ctx.measureText(v.codigo).width;
          if (codeW > maxTextW) {
            fSizeCode = Math.max(7, Math.floor(fSizeCode * (maxTextW / codeW)));
            ctx.font = '700 ' + fSizeCode + 'px Inter, -apple-system, sans-serif';
          }
          ctx.lineWidth = Math.min(Math.max(2.4 / scale, 1.2), Math.max(1.1, fSizeCode * 0.22));
          ctx.strokeText(v.codigo, cx, v.y + v.h * ry1);
          ctx.fillText(v.codigo, cx, v.y + v.h * ry1);

          let fSizeVar = Math.min(12.5, Math.max(6.5, Math.round(fSizeCode * 0.66)));
          ctx.font = '600 ' + fSizeVar + 'px Inter, -apple-system, sans-serif';
          const varStr = v.Variedad || '';
          let varW = ctx.measureText(varStr).width;
          if (varW > maxTextW) {
            fSizeVar = Math.max(6, Math.floor(fSizeVar * (maxTextW / varW)));
            ctx.font = '600 ' + fSizeVar + 'px Inter, -apple-system, sans-serif';
          }
          ctx.strokeText(varStr, cx, v.y + v.h * ry2);
          ctx.fillText(varStr, cx, v.y + v.h * ry2);

          // Línea 3: dato dinámico según modo
          let line3 = '';
          if (eData) {
            const pts = Number(eData.n_puntos) || 0;
            if (currentMode === 'calor' && pts > 0 && !isNaN(Number(eData.metrica_val))) {
              line3 = Number(eData.metrica_val).toFixed(1) + ' /pto • ' + pts + ' pts';
            } else if (pts > 0) {
              line3 = pts + (pts === 1 ? ' pto' : ' pts') + (eData.dia_principal ? ' • ' + String(eData.dia_principal).slice(0, 3) : '');
            } else if (eData.estado === 'faltante') {
              line3 = 'Faltante' + (eData.dia_principal ? ' • ' + String(eData.dia_principal).slice(0, 3) : '');
            }
          }
          if (line3) {
            let fSize3 = Math.min(11.5, Math.max(6.2, Math.round(fSizeCode * 0.60)));
            ctx.font = '700 ' + fSize3 + 'px Inter, -apple-system, sans-serif';
            let w3 = ctx.measureText(line3).width;
            if (w3 > maxTextW) {
              fSize3 = Math.max(5.8, Math.floor(fSize3 * (maxTextW / w3)));
              ctx.font = '700 ' + fSize3 + 'px Inter, -apple-system, sans-serif';
            }
            ctx.strokeText(line3, cx, v.y + v.h * ry3);
            ctx.fillText(line3, cx, v.y + v.h * ry3);
          }
        } else {
          let fSizeZoom = Math.min(20, Math.max(8, Math.floor(v.w * 0.14)));
          ctx.font = '700 ' + fSizeZoom + 'px Inter, -apple-system, sans-serif';
          let zW = ctx.measureText(v.codigo).width;
          if (zW > maxTextW) {
            fSizeZoom = Math.max(7, Math.floor(fSizeZoom * (maxTextW / zW)));
            ctx.font = '700 ' + fSizeZoom + 'px Inter, -apple-system, sans-serif';
          }
          ctx.lineWidth = Math.min(Math.max(2.6 / scale, 1.3), Math.max(1.2, fSizeZoom * 0.24));
          const midY = isTriangle ? 0.72 : (isSlopedTop ? 0.62 : 0.50);
          ctx.strokeText(v.codigo, cx, v.y + v.h * midY);
          ctx.fillText(v.codigo, cx, v.y + v.h * midY);
        }
        ctx.restore();
      }
    }

    // Banners de identificación de módulos
    if (scale > 0.20) {
      ctx.save();
      ctx.globalAlpha = 1.0;
      ctx.textAlign = 'center';
      ctx.textBaseline = 'middle';
      const moduleBanners = [
        { text: 'MÓDULO 12', x: 4294, y: 1420, w: 1554, h: 28, bg: '#FCE7F3', border: '#F472B6', col: '#831843' },
        { text: 'MÓDULO 7',  x: 5900, y: 865,  w: 748,  h: 28, bg: '#CFFAFE', border: '#06B6D4', col: '#164E63' },
        { text: 'MÓDULO 6',  x: 6788, y: 355,  w: 1412, h: 28, bg: '#D1FAE5', border: '#10B981', col: '#064E3B' },
        { text: 'MÓDULO 5',  x: 6788, y: 1505, w: 1412, h: 28, bg: '#D1FAE5', border: '#10B981', col: '#064E3B' },
        { text: 'MÓDULO 4',  x: 6788, y: 2020, w: 1412, h: 28, bg: '#D1FAE5', border: '#10B981', col: '#064E3B' },
        { text: 'MÓDULO 3',  x: 8320, y: 355,  w: 2243, h: 28, bg: '#E0F2FE', border: '#38BDF8', col: '#0C4A6E' },
        { text: 'MÓDULO 2',  x: 8320, y: 1505, w: 1186, h: 28, bg: '#FFEDD5', border: '#FB923C', col: '#7C2D12' },
        { text: 'MÓDULO 1',  x: 9596, y: 1505, w: 967,  h: 28, bg: '#FEF08A', border: '#FACC15', col: '#713F12' },
        { text: 'MÓDULO 13', x: 8320, y: 2655, w: 1186, h: 28, bg: '#E0E7FF', border: '#818CF8', col: '#312E81' },
        { text: 'MÓDULO 14', x: 9596, y: 2655, w: 967,  h: 28, bg: '#EDE9FE', border: '#A78BFA', col: '#4C1D95' },
        { text: 'MÓDULO 10', x: 4060, y: 5075, w: 1788, h: 28, bg: '#FFEDD5', border: '#FB923C', col: '#7C2D12' },
        { text: 'MÓDULO 11', x: 4790, y: 3165, w: 1058, h: 26, bg: '#86EFAC', border: '#22C55E', col: '#14532D' },
        { text: 'MÓDULO 9',  x: 4790, y: 4275, w: 1058, h: 26, bg: '#86EFAC', border: '#22C55E', col: '#14532D' }
      ];
      for (let i = 0; i < moduleBanners.length; i++) {
        const mb = moduleBanners[i];
        if (mb.x + mb.w >= viewLeft && mb.x <= viewRight && mb.y + mb.h >= viewTop && mb.y <= viewBottom) {
          ctx.fillStyle = mb.bg;
          ctx.strokeStyle = mb.border;
          ctx.lineWidth = Math.max(1.4 / scale, 1.1);
          ctx.fillRect(mb.x, mb.y, mb.w, mb.h);
          ctx.strokeRect(mb.x, mb.y, mb.w, mb.h);
          ctx.fillStyle = mb.col;
          ctx.font = '700 13px Inter, -apple-system, sans-serif';
          ctx.fillText(mb.text, mb.x + mb.w / 2, mb.y + mb.h / 2);
        }
      }
      ctx.restore();
    }

    ctx.restore();
    ctx.restore();
  }

  function buildTooltipHtml(v, eData) {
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
      if (currentMode === 'calor' && pts > 0 && !isNaN(Number(eData.metrica_val))) {
        const isCount = (currentMetricLabel === 'Plantas' || currentMetricLabel === 'Plantas Evaluadas' || currentMetricLabel === 'N° Puntos' || currentMetricLabel === 'N° Puntos Evaluados');
        const unitTt = isCount ? '' : ' /pl';
        body += `<div class="ek-tt-row"><span>${currentMetricLabel}:</span><b style="color:#047857;">${Number(eData.metrica_val).toFixed(2)}${unitTt}</b></div>`;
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
        <strong>${v.codigo}</strong>
        <span>${v.Variedad || ''}</span>
      </div>
      <div class="ek-tt-sub">Módulo ${v.Módulo_Sub || v.Módulo} • Turno ${v.Turno} • ${v.Área || '—'} ha</div>
      ${body}
      <div class="ek-tt-hint">Clic en la válvula para ver detalle y tendencia</div>
    `;
  }

  function applyPayload(data) {
    if (!data) return;
    LAST_PAYLOAD = data;
    parseValvesCatalog();

    currentMode = data.modo || 'auditoria';
    currentMetricLabel = data.metrica_label || 'Botones Florales';
    currentMaxVal = Number(data.max_val) || 1;

    const newFilterSig = (data.ids_filtrados && Array.isArray(data.ids_filtrados))
      ? data.ids_filtrados.slice().sort().join(',')
      : '';
    const filterChanged = (lastFilterSig !== null && lastFilterSig !== newFilterSig);
    lastFilterSig = newFilterSig;

    if (data.ids_filtrados && Array.isArray(data.ids_filtrados) && data.ids_filtrados.length > 0) {
      filteredIds = new Set(data.ids_filtrados.map(id => String(id).trim().toUpperCase()));
    } else {
      filteredIds = null;
    }

    buildEvalMap(data.valvulas || []);
    renderLegend();

    if (canvas && wrapper) {
      resizeCanvas();
      if (!hasInitialCentered || filterChanged || data.auto_center === true) {
        hasInitialCentered = true;
        resetView();
      } else {
        render();
      }
    }
  }

  function bindCanvasEvents() {
    if (!canvas || canvas._hasConteoMapEvents) return;
    canvas._hasConteoMapEvents = true;

    if (window.ResizeObserver && wrapper) {
      new ResizeObserver(() => {
        if (wrapper && wrapper.offsetWidth > 0 && wrapper.offsetHeight > 0) {
          resizeCanvas();
        }
      }).observe(wrapper);
    }

    canvas.addEventListener('mousedown', e => {
      if (e.button !== 0) return;
      isPanning = true;
      dragMoved = false;
      downX = e.clientX;
      downY = e.clientY;
      startX = e.clientX - panX;
      startY = e.clientY - panY;
      canvas.style.cursor = 'grabbing';
    });

    canvas.addEventListener('mousemove', e => {
      const rect = canvas.getBoundingClientRect();
      const mx = e.clientX - rect.left;
      const my = e.clientY - rect.top;

      if (isPanning) {
        if (Math.hypot(e.clientX - downX, e.clientY - downY) > 4) {
          dragMoved = true;
        }
        panX = e.clientX - startX;
        panY = e.clientY - startY;
        if (tooltip) tooltip.style.display = 'none';
        render();
        return;
      }

      const wx = (mx - panX) / scale;
      const wy = (my - panY) / scale;
      const v = findValveAt(wx, wy);
      canvas.style.cursor = v ? 'pointer' : 'grab';

      if (v !== hoveredValve) {
        hoveredValve = v;
        render();
      }
      if (v && tooltip) {
        const eData = getEvalForValve(v);
        tooltip.innerHTML = buildTooltipHtml(v, eData);
        tooltip.style.display = 'block';
        const ttW = 265;
        const ttH = 210;
        const left = (mx + ttW + 18 > rect.width) ? Math.max(10, mx - ttW - 14) : (mx + 14);
        const top  = (my + ttH + 18 > rect.height) ? Math.max(10, my - ttH - 10) : (my + 14);
        tooltip.style.left = left + 'px';
        tooltip.style.top  = top + 'px';
      } else if (tooltip) {
        tooltip.style.display = 'none';
      }
    });

    canvas.addEventListener('mouseleave', () => {
      hoveredValve = null;
      if (tooltip) tooltip.style.display = 'none';
      render();
    });

    canvas.addEventListener('mouseup', e => {
      if (!isPanning) return;
      isPanning = false;
      canvas.style.cursor = hoveredValve ? 'pointer' : 'grab';

      if (!dragMoved && e.button === 0) {
        const rect = canvas.getBoundingClientRect();
        const wx = (e.clientX - rect.left - panX) / scale;
        const wy = (e.clientY - rect.top - panY) / scale;
        const v = findValveAt(wx, wy);
        if (v && window.Shiny && Shiny.setInputValue) {
          selectedValveId = v.id;
          render();
          Shiny.setInputValue('mapa_valvula_click', {
            id: v.id,
            codigo: v.codigo,
            codigo_norm: v.codigo_norm || v.codigo,
            modulo: String(v.Módulo),
            modulo_sub: String(v.Módulo_Sub || v.Módulo),
            turno: Number(v.Turno),
            valvula: Number(v.Válvula),
            variedad: String(v.Variedad || ''),
            area: Number(v.Área || 0),
            ts: Date.now()
          }, { priority: 'event' });
        }
      }
    });

    canvas.addEventListener('wheel', e => {
      e.preventDefault();
      const rect = canvas.getBoundingClientRect();
      const mx = e.clientX - rect.left;
      const my = e.clientY - rect.top;
      const zoom = e.deltaY < 0 ? 1.15 : 0.87;
      const newScale = Math.min(Math.max(scale * zoom, 0.05), 4.0);
      panX = mx - (mx - panX) * (newScale / scale);
      panY = my - (my - panY) * (newScale / scale);
      scale = newScale;
      render();
    }, { passive: false });
  }

  function bindButtons() {
    const bIn = document.getElementById('btn_conteo_mapa_zoom_in');
    if (bIn && !bIn._bound) {
      bIn._bound = true;
      bIn.addEventListener('click', () => {
        if (!canvas) return;
        const rect = canvas.getBoundingClientRect();
        const mx = rect.width / 2, my = rect.height / 2;
        const newScale = Math.min(scale * 1.25, 4.0);
        panX = mx - (mx - panX) * (newScale / scale);
        panY = my - (my - panY) * (newScale / scale);
        scale = newScale;
        render();
      });
    }

    const bOut = document.getElementById('btn_conteo_mapa_zoom_out');
    if (bOut && !bOut._bound) {
      bOut._bound = true;
      bOut.addEventListener('click', () => {
        if (!canvas) return;
        const rect = canvas.getBoundingClientRect();
        const mx = rect.width / 2, my = rect.height / 2;
        const newScale = Math.max(scale * 0.80, 0.05);
        panX = mx - (mx - panX) * (newScale / scale);
        panY = my - (my - panY) * (newScale / scale);
        scale = newScale;
        render();
      });
    }

    const bReset = document.getElementById('btn_conteo_mapa_reset');
    if (bReset && !bReset._bound) {
      bReset._bound = true;
      bReset.addEventListener('click', () => resetView());
    }
  }

  function initConteoMapa() {
    wrapper = document.getElementById('conteo-mapa-wrapper');
    canvas  = document.getElementById('conteoMapaCanvas');
    tooltip = document.getElementById('conteo-mapa-tooltip');
    if (!wrapper || !canvas) return false;

    ctx = canvas.getContext('2d');
    parseValvesCatalog();
    bindCanvasEvents();
    bindButtons();

    if (LAST_PAYLOAD) {
      applyPayload(LAST_PAYLOAD);
    } else {
      renderLegend();
      resizeCanvas();
      resetView();
    }
    return true;
  }

  window.addEventListener('mouseup', () => { isPanning = false; });
  window.addEventListener('resize', () => {
    if (canvas && wrapper) resizeCanvas();
  });

  // Auto-detectar cuando ui_main_content monta el canvas del mapa
  document.addEventListener('DOMContentLoaded', () => {
    initConteoMapa();
    const obs = new MutationObserver(() => {
      const c = document.getElementById('conteoMapaCanvas');
      if (c && c !== canvas) {
        initConteoMapa();
        requestAnimationFrame(() => {
          resizeCanvas();
          resetView();
        });
      }
    });
    if (document.body) obs.observe(document.body, { childList: true, subtree: true });
  });

  if (window.Shiny) {
    Shiny.addCustomMessageHandler('actualizar_mapa_conteo', function(data) {
      LAST_PAYLOAD = data;
      const mounted = initConteoMapa();
      if (mounted) {
        applyPayload(data);
        requestAnimationFrame(() => {
          resizeCanvas();
          if (data && data.auto_center !== false) resetView();
        });
      }
    });

    Shiny.addCustomMessageHandler('centrar_mapa_conteo', function(data) {
      resetView();
    });
  }

})();
