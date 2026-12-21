/* ==============================================================================
   MOTOR CANVAS 2D PARA POLÍGONOS KMZ COMPILADOS (60 FPS + BENCHMARK REAL)
   Renderiza las 779 geometrías del KMZ desde kmz_geometria.json, aplica capas de
   color dinámicas enviadas desde Shiny, soporta zoom/pan, hover tooltip y click.
   ============================================================================== */

(function() {
  let kmzPolygons = [];
  let kmzLoaded = false;
  let fetchMs = 0;
  let lastRenderMs = 0;
  let valueMap = {};
  let activeMetricLabel = "Rendimiento (kg/ha)";
  let activeUnit = "kg/ha";
  let activePalette = "emerald";
  let activeMin = 0;
  let activeMax = 100;
  let selectedId = null;
  let hoveredId = null;

  // Camera transform (pan & zoom)
  let cam = { scale: 1, tx: 0, ty: 0 };
  let isDragging = false;
  let dragStart = { x: 0, y: 0, tx: 0, ty: 0 };

  const PALETTES = {
    emerald: ["#ECFDF5", "#A7F3D0", "#34D399", "#059669", "#065F46"],
    blue:    ["#EFF6FF", "#BFDBFE", "#60A5FA", "#2563EB", "#1E3A8A"],
    amber:   ["#FFFBEB", "#FDE68A", "#FBBF24", "#D97706", "#92400E"],
    thermal: ["#2563EB", "#60A5FA", "#FDE68A", "#F97316", "#DC2626"],
    violet:  ["#F5F3FF", "#DDD6FE", "#A78BFA", "#7C3AED", "#4C1D95"]
  };

  function hexToRgb(hex) {
    const c = parseInt(hex.slice(1), 16);
    return [(c >> 16) & 255, (c >> 8) & 255, c & 255];
  }

  function interpColor(t, paletteName) {
    const pal = PALETTES[paletteName] || PALETTES.emerald;
    const clamped = Math.max(0, Math.min(1, t));
    const idx = clamped * (pal.length - 1);
    const i0 = Math.floor(idx);
    const i1 = Math.min(pal.length - 1, i0 + 1);
    const f = idx - i0;
    const c0 = hexToRgb(pal[i0]);
    const c1 = hexToRgb(pal[i1]);
    const r = Math.round(c0[0] + (c1[0] - c0[0]) * f);
    const g = Math.round(c0[1] + (c1[1] - c0[1]) * f);
    const b = Math.round(c0[2] + (c1[2] - c0[2]) * f);
    return `rgb(${r},${g},${b})`;
  }

  function updateLegend() {
    const leg = document.getElementById("kmz-legend-box");
    if (!leg) return;
    const pal = PALETTES[activePalette] || PALETTES.emerald;
    const grad = `linear-gradient(90deg, ${pal.join(", ")})`;
    leg.innerHTML = `
      <div style="font-weight:600;color:#0F172A;">${activeMetricLabel}</div>
      <div class="legend-bar" style="background:${grad};"></div>
      <div style="display:flex;justify-content:space-between;color:#64748B;font-variant-numeric:tabular-nums;">
        <span>${Number(activeMin).toLocaleString(undefined,{maximumFractionDigits:1})} ${activeUnit}</span>
        <span>${Number(activeMax).toLocaleString(undefined,{maximumFractionDigits:1})} ${activeUnit}</span>
      </div>
    `;
  }

  function updateBenchmarkUI() {
    const el = document.getElementById("kmz-bench-client");
    if (!el) return;
    el.innerHTML = `<strong>Canvas 2D:</strong> Fetch JSON <strong>${fetchMs.toFixed(1)} ms</strong> · Render 779 polígonos <strong>${lastRenderMs.toFixed(1)} ms</strong>`;
  }

  function getCanvasTransform(canvas) {
    const w = canvas.clientWidth || 800;
    const h = canvas.clientHeight || 500;
    const pad = 22;
    const baseSize = Math.min(w - pad * 2, h - pad * 2);
    const ox = (w - baseSize) / 2;
    const oy = (h - baseSize) / 2;
    return { w, h, baseSize, ox, oy };
  }

  function toScreen(nx, ny, tf) {
    const sx = (tf.ox + nx * tf.baseSize) * cam.scale + cam.tx;
    const sy = (tf.oy + ny * tf.baseSize) * cam.scale + cam.ty;
    return [sx, sy];
  }

  function drawCanvas() {
    const canvas = document.getElementById("kmz-canvas-el");
    if (!canvas || !kmzLoaded) return;
    const t0 = performance.now();
    const dpr = window.devicePixelRatio || 1;
    const tf = getCanvasTransform(canvas);
    if (canvas.width !== Math.round(tf.w * dpr) || canvas.height !== Math.round(tf.h * dpr)) {
      canvas.width = Math.round(tf.w * dpr);
      canvas.height = Math.round(tf.h * dpr);
    }
    const ctx = canvas.getContext("2d");
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    ctx.clearRect(0, 0, tf.w, tf.h);

    const span = (activeMax - activeMin) > 1e-6 ? (activeMax - activeMin) : 1;

    for (let i = 0; i < kmzPolygons.length; i++) {
      const p = kmzPolygons[i];
      const info = valueMap[p.id];
      const isFilteredOut = info && info.dim === true;
      const isHover = p.id === hoveredId;
      const isSel = p.id === selectedId;

      ctx.beginPath();
      for (let k = 0; k < p.pts.length; k++) {
        const [sx, sy] = toScreen(p.pts[k][0], p.pts[k][1], tf);
        if (k === 0) ctx.moveTo(sx, sy);
        else ctx.lineTo(sx, sy);
      }
      ctx.closePath();

      if (!p.v) {
        ctx.fillStyle = "#E2E8F0";
        ctx.strokeStyle = "#CBD5E1";
        ctx.lineWidth = 0.6;
      } else if (isFilteredOut) {
        ctx.fillStyle = "#F1F5F9";
        ctx.strokeStyle = "#E2E8F0";
        ctx.lineWidth = 0.5;
      } else if (info && info.val !== null && info.val !== undefined && !isNaN(info.val)) {
        const t = (info.val - activeMin) / span;
        ctx.fillStyle = interpColor(t, activePalette);
        ctx.strokeStyle = isSel ? "#0F172A" : (isHover ? "#0F172A" : "rgba(15,23,42,0.28)");
        ctx.lineWidth = isSel ? 2.2 : (isHover ? 1.8 : 0.75);
      } else {
        ctx.fillStyle = "#E2E8F0";
        ctx.strokeStyle = isHover ? "#0F172A" : "rgba(15,23,42,0.18)";
        ctx.lineWidth = isHover ? 1.5 : 0.6;
      }

      ctx.fill();
      ctx.stroke();
    }

    lastRenderMs = performance.now() - t0;
    updateBenchmarkUI();
  }

  function pointInPoly(px, py, pts, tf) {
    let inside = false;
    for (let i = 0, j = pts.length - 1; i < pts.length; j = i++) {
      const [xi, yi] = toScreen(pts[i][0], pts[i][1], tf);
      const [xj, yj] = toScreen(pts[j][0], pts[j][1], tf);
      const intersect = ((yi > py) !== (yj > py)) && (px < (xj - xi) * (py - yi) / ((yj - yi) || 1e-9) + xi);
      if (intersect) inside = !inside;
    }
    return inside;
  }

  function hitTest(mx, my) {
    const canvas = document.getElementById("kmz-canvas-el");
    if (!canvas) return null;
    const tf = getCanvasTransform(canvas);
    for (let i = kmzPolygons.length - 1; i >= 0; i--) {
      const p = kmzPolygons[i];
      if (pointInPoly(mx, my, p.pts, tf)) return p;
    }
    return null;
  }

  function attachEvents() {
    const canvas = document.getElementById("kmz-canvas-el");
    if (!canvas || canvas.dataset.bound === "1") return;
    canvas.dataset.bound = "1";

    canvas.addEventListener("wheel", function(e) {
      e.preventDefault();
      const rect = canvas.getBoundingClientRect();
      const mx = e.clientX - rect.left;
      const my = e.clientY - rect.top;
      const factor = e.deltaY < 0 ? 1.18 : 0.85;
      const newScale = Math.max(0.7, Math.min(18, cam.scale * factor));
      const ratio = newScale / cam.scale;
      cam.tx = mx - (mx - cam.tx) * ratio;
      cam.ty = my - (my - cam.ty) * ratio;
      cam.scale = newScale;
      drawCanvas();
    }, { passive: false });

    canvas.addEventListener("mousedown", function(e) {
      isDragging = true;
      dragStart = { x: e.clientX, y: e.clientY, tx: cam.tx, ty: cam.ty, moved: false };
    });

    window.addEventListener("mousemove", function(e) {
      if (isDragging) {
        const dx = e.clientX - dragStart.x;
        const dy = e.clientY - dragStart.y;
        if (Math.abs(dx) > 3 || Math.abs(dy) > 3) dragStart.moved = true;
        cam.tx = dragStart.tx + dx;
        cam.ty = dragStart.ty + dy;
        drawCanvas();
        return;
      }
      const rect = canvas.getBoundingClientRect();
      if (e.clientX < rect.left || e.clientX > rect.right || e.clientY < rect.top || e.clientY > rect.bottom) {
        const tip = document.getElementById("kmz-tooltip-el");
        if (tip) tip.style.display = "none";
        return;
      }
      const mx = e.clientX - rect.left;
      const my = e.clientY - rect.top;
      const hit = hitTest(mx, my);
      const tip = document.getElementById("kmz-tooltip-el");
      if (hit) {
        if (hoveredId !== hit.id) {
          hoveredId = hit.id;
          drawCanvas();
        }
        if (tip) {
          const info = valueMap[hit.id];
          const valStr = (info && info.val !== null && info.val !== undefined && !isNaN(info.val))
            ? `${Number(info.val).toLocaleString(undefined,{maximumFractionDigits:1})} ${activeUnit}`
            : "Sin evaluación";
          const extra = info && info.extra ? `<div style="color:#CBD5E1;margin-top:3px;">${info.extra}</div>` : "";
          tip.innerHTML = `
            <div style="font-weight:700;font-size:12.5px;">${hit.id}</div>
            <div style="color:#94A3B8;font-size:11px;">${hit.var || "Infraestructura"} · ${hit.brd || ""} · ${hit.ha || 0} ha</div>
            <div style="margin-top:4px;font-weight:600;color:#38BDF8;">${activeMetricLabel}: ${valStr}</div>
            ${extra}
          `;
          tip.style.display = "block";
          tip.style.left = Math.min(rect.width - 260, mx + 14) + "px";
          tip.style.top = Math.max(8, my - 10) + "px";
        }
      } else {
        if (hoveredId !== null) {
          hoveredId = null;
          drawCanvas();
        }
        if (tip) tip.style.display = "none";
      }
    });

    window.addEventListener("mouseup", function(e) {
      if (!isDragging) return;
      isDragging = false;
      if (!dragStart.moved) {
        const rect = canvas.getBoundingClientRect();
        const hit = hitTest(e.clientX - rect.left, e.clientY - rect.top);
        if (hit && hit.v) {
          selectedId = hit.id;
          drawCanvas();
          if (window.Shiny) {
            Shiny.setInputValue("mapa_valvula_click", {
              id: hit.id,
              mod: hit.mod,
              tur: hit.tur,
              val: hit.val,
              var: hit.var,
              brd: hit.brd,
              ts: Date.now()
            }, { priority: "event" });
          }
        }
      }
    });

    window.addEventListener("resize", drawCanvas);
  }

  window.acpResetKmzCam = function() {
    cam = { scale: 1, tx: 0, ty: 0 };
    drawCanvas();
  };

  window.acpZoomKmz = function(factor) {
    const canvas = document.getElementById("kmz-canvas-el");
    if (!canvas) return;
    const cx = canvas.clientWidth / 2;
    const cy = canvas.clientHeight / 2;
    const newScale = Math.max(0.7, Math.min(18, cam.scale * factor));
    const ratio = newScale / cam.scale;
    cam.tx = cx - (cx - cam.tx) * ratio;
    cam.ty = cy - (cy - cam.ty) * ratio;
    cam.scale = newScale;
    drawCanvas();
  };

  function ensureLoadedAndDraw() {
    attachEvents();
    if (kmzLoaded) {
      drawCanvas();
      return;
    }
    const t0 = performance.now();
    fetch("kmz_geometria.json")
      .then(r => r.json())
      .then(data => {
        fetchMs = performance.now() - t0;
        kmzPolygons = data.polygons || [];
        kmzLoaded = true;
        updateLegend();
        drawCanvas();
      })
      .catch(err => console.error("Error cargando kmz_geometria.json:", err));
  }

  if (window.Shiny) {
    Shiny.addCustomMessageHandler("acp_update_kmz_canvas", function(payload) {
      valueMap = payload.values || {};
      activeMetricLabel = payload.label || "Indicador";
      activeUnit = payload.unit || "";
      activePalette = payload.palette || "emerald";
      activeMin = payload.min !== undefined ? payload.min : 0;
      activeMax = payload.max !== undefined ? payload.max : 100;
      updateLegend();
      ensureLoadedAndDraw();
    });
  }

  document.addEventListener("DOMContentLoaded", function() {
    setTimeout(ensureLoadedAndDraw, 150);
  });
})();
