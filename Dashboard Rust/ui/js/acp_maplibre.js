/* ==============================================================================
   ACP MAPLIBRE GL JS (WebGL 60 FPS) — MAPA SATELITAL KMZ CON ROTACIÓN POR GRADOS,
   PANTALLA COMPLETA, SOMBREADO DE MÓDULOS Y PINTADO POR 10% (SUTHERLAND-HODGMAN)
   ============================================================================== */

(function() {
  const BEARING_POLIGONOS = 57;
  const RAD_ROT = (62.2 * Math.PI) / 180;
  const COS_R = Math.cos(RAD_ROT);
  const SIN_R = Math.sin(RAD_ROT);
  const COS_LAT = Math.cos((-7.026 * Math.PI) / 180);

  const DAY_COLORS = {
    "lunes":     "#EF4444",
    "martes":    "#0EA5E9",
    "miercoles": "#F97316",
    "miércoles": "#F97316",
    "jueves":    "#EAB308",
    "viernes":   "#22C55E",
    "sabado":    "#A855F7",
    "sábado":    "#A855F7"
  };

  let map = null;
  let baseGeojson = null;
  let cellsGeojson = null;
  let modulosGeojson = null;
  let modLabelsMarkers = [];
  let groupLabelsMarkers = [];
  let showModulos = true;
  let isGroupedMode = false;
  let pendingPayload = null;
  let hoverIdx = null;
  let mapReady = false;
  let lastFocusSigM1 = "";

  function getFeatureModulo(f) {
    if (!f || !f.properties) return "";
    if (f.properties.Modulo !== undefined && f.properties.Modulo !== null && String(f.properties.Modulo).trim() !== "") {
      return String(f.properties.Modulo).trim();
    }
    const cod = String(f.properties.codigo_norm || "");
    const m = cod.match(/^M([^-]+)-/i);
    return m ? m[1] : "";
  }

  function getRingCoords(f) {
    if (!f || !f.geometry) return null;
    if (f.geometry.type === "Polygon") return f.geometry.coordinates[0];
    if (f.geometry.type === "MultiPolygon") return f.geometry.coordinates[0][0];
    return null;
  }

  function computeBbox(features) {
    let minLng = Infinity, minLat = Infinity, maxLng = -Infinity, maxLat = -Infinity;
    for (let i = 0; i < features.length; i++) {
      const coords = getRingCoords(features[i]);
      if (!coords) continue;
      for (let k = 0; k < coords.length; k++) {
        const pt = coords[k];
        if (pt[0] < minLng) minLng = pt[0];
        if (pt[0] > maxLng) maxLng = pt[0];
        if (pt[1] < minLat) minLat = pt[1];
        if (pt[1] > maxLat) maxLat = pt[1];
      }
    }
    if (!isFinite(minLng)) return null;
    return {
      bounds: [[minLng, minLat], [maxLng, maxLat]],
      center: [(minLng + maxLng) / 2, (minLat + maxLat) / 2]
    };
  }

  function focusValveWithModuleView(targetMap, gj, clickedFeature) {
    if (!targetMap || !gj || !clickedFeature) return;
    const valveBox = computeBbox([clickedFeature]);
    if (!valveBox) return;
    const mod = getFeatureModulo(clickedFeature);
    let targetZoom = 14.35;
    if (mod) {
      const modFeats = gj.features.filter(f => f.properties && f.properties.es_valvula && getFeatureModulo(f) === mod);
      const modBox = computeBbox(modFeats);
      if (modBox && typeof targetMap.cameraForBounds === "function") {
        const cam = targetMap.cameraForBounds(modBox.bounds, {
          padding: 48,
          bearing: targetMap.getBearing(),
          maxZoom: 14.7
        });
        if (cam && isFinite(cam.zoom)) {
          targetZoom = Math.min(Math.max(cam.zoom, 13.4), 14.7);
        }
      }
    }
    targetMap.easeTo({
      center: valveBox.center,
      zoom: targetZoom,
      bearing: targetMap.getBearing(),
      duration: 340
    });
  }

  function fitMapToIdxs(targetMap, gj, focusIdxs, prevSig) {
    if (!targetMap || !gj) return prevSig;
    const arr = Array.isArray(focusIdxs) ? focusIdxs : [];
    const sig = arr.length > 0 ? arr.slice(0, 60).join("|") + "#" + arr.length : "";
    if (sig === prevSig) return prevSig;
    if (arr.length === 0) {
      targetMap.easeTo({ center: [-79.559, -7.026], zoom: 12.55, bearing: targetMap.getBearing(), duration: 200 });
      return sig;
    }
    const setIds = new Set(arr.map(x => String(x)));
    const matched = [];
    const mods = new Set();
    for (let i = 0; i < gj.features.length; i++) {
      const f = gj.features[i];
      if (!f.properties || !f.properties.es_valvula || !f.geometry) continue;
      if (!setIds.has(String(f.properties.idx))) continue;
      matched.push(f);
      const m = getFeatureModulo(f);
      if (m) mods.add(m);
    }
    const selBox = computeBbox(matched);
    if (!selBox) return sig;

    // Si el filtro apunta a una o pocas válvulas dentro de un mismo módulo, centrar en la selección con vista al módulo
    if (mods.size === 1 && matched.length > 0 && matched.length <= 12) {
      const onlyMod = Array.from(mods)[0];
      const modFeats = gj.features.filter(f => f.properties && f.properties.es_valvula && getFeatureModulo(f) === onlyMod);
      const modBox = computeBbox(modFeats);
      if (modBox && typeof targetMap.cameraForBounds === "function") {
        const cam = targetMap.cameraForBounds(modBox.bounds, {
          padding: 48,
          bearing: targetMap.getBearing(),
          maxZoom: 14.7
        });
        const z = cam && isFinite(cam.zoom) ? Math.min(Math.max(cam.zoom, 13.4), 14.7) : 14.3;
        targetMap.easeTo({
          center: selBox.center,
          zoom: z,
          bearing: targetMap.getBearing(),
          duration: 260
        });
        return sig;
      }
    }

    targetMap.fitBounds(selBox.bounds, {
      padding: 46,
      bearing: targetMap.getBearing(),
      maxZoom: 14.8,
      duration: 240
    });
    return sig;
  }

  const SAT_STYLE = {
    version: 8,
    sources: {
      esri: {
        type: "raster",
        tiles: ["https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}"],
        tileSize: 256,
        attribution: "Esri World Imagery"
      }
    },
    layers: [
      { id: "bg-solid", type: "background", paint: { "background-color": "#F8FAFC" } },
      { id: "bg-raster", type: "raster", source: "esri" }
    ]
  };

  function toLocal(pt, lon0, lat0) {
    const dx = (pt[0] - lon0) * COS_LAT;
    const dy = (pt[1] - lat0);
    return [dx * COS_R - dy * SIN_R, dx * SIN_R + dy * COS_R];
  }

  function toGeo(xy, lon0, lat0) {
    const dx = xy[0] * COS_R + xy[1] * SIN_R;
    const dy = -xy[0] * SIN_R + xy[1] * COS_R;
    return [lon0 + dx / COS_LAT, lat0 + dy];
  }

  function clipHalfPlane(poly, axis, val, keepGreater) {
    if (!poly || poly.length < 3) return [];
    const out = [];
    const inside = p => keepGreater ? (p[axis] >= val - 1e-12) : (p[axis] <= val + 1e-12);
    for (let i = 0; i < poly.length; i++) {
      const curr = poly[i];
      const prev = poly[(i + poly.length - 1) % poly.length];
      const currIn = inside(curr);
      const prevIn = inside(prev);
      if (currIn !== prevIn) {
        const denom = curr[axis] - prev[axis];
        const t = Math.abs(denom) > 1e-12 ? (val - prev[axis]) / denom : 0;
        out.push([prev[0] + t * (curr[0] - prev[0]), prev[1] + t * (curr[1] - prev[1])]);
      }
      if (currIn) out.push(curr);
    }
    return out;
  }

  function buildCellsGeojson(gj) {
    const features = [];
    for (let i = 0; i < gj.features.length; i++) {
      const f = gj.features[i];
      if (!f.properties.es_valvula || !f.geometry || f.geometry.type !== "Polygon") continue;
      const ring = f.geometry.coordinates[0];
      if (!ring || ring.length < 4) continue;

      const pts = ring.slice(0, ring.length - 1);
      let lon0 = 0, lat0 = 0;
      for (let k = 0; k < pts.length; k++) { lon0 += pts[k][0]; lat0 += pts[k][1]; }
      lon0 /= pts.length; lat0 /= pts.length;

      const localPts = pts.map(p => toLocal(p, lon0, lat0));
      let minX = Infinity, maxX = -Infinity, minY = Infinity, maxY = -Infinity;
      for (let k = 0; k < localPts.length; k++) {
        if (localPts[k][0] < minX) minX = localPts[k][0];
        if (localPts[k][0] > maxX) maxX = localPts[k][0];
        if (localPts[k][1] < minY) minY = localPts[k][1];
        if (localPts[k][1] > maxY) maxY = localPts[k][1];
      }

      const spanX = maxX - minX;
      const spanY = maxY - minY;
      const axis = spanX >= spanY ? 0 : 1;
      const vMin = axis === 0 ? minX : minY;
      const vMax = axis === 0 ? maxX : maxY;
      const step = (vMax - vMin) / 10;
      if (step <= 1e-10) continue;

      for (let s = 0; s < 10; s++) {
        const a = axis === 0 ? (vMin + s * step) : (vMax - (s + 1) * step);
        const b = axis === 0 ? (vMin + (s + 1) * step) : (vMax - s * step);
        let sub = clipHalfPlane(localPts, axis, a, true);
        sub = clipHalfPlane(sub, axis, b, false);
        if (sub.length < 3) continue;

        const geoRing = sub.map(p => toGeo(p, lon0, lat0));
        geoRing.push(geoRing[0]);
        features.push({
          type: "Feature",
          properties: { idx: f.properties.idx, slot: s, _fill: "#CBD5E1", _op: 0 },
          geometry: { type: "Polygon", coordinates: [geoRing] }
        });
      }
    }
    return { type: "FeatureCollection", features: features };
  }

  function syncBearingInput(deg) {
    const norm = ((Math.round(deg) % 360) + 360) % 360;
    const inp = document.getElementById("ml-deg-input");
    if (inp && document.activeElement !== inp) inp.value = norm;
  }

  function applyColorsAndLegend(payload) {
    if (!map || !mapReady || !baseGeojson || !payload) return;
    const t0 = performance.now();
    const stylesByIdx = payload.styles || {};
    const useCells = payload.use_cells === true;

    for (let i = 0; i < baseGeojson.features.length; i++) {
      const f = baseGeojson.features[i];
      const st = stylesByIdx[String(f.properties.idx)];
      if (st) {
        const hasCellPaint = useCells && Array.isArray(st.cells) && st.cells.length > 0;
        f.properties._fill = st.fill || "#CBD5E1";
        f.properties._op   = hasCellPaint ? 0.14 : (st.op !== undefined ? st.op : 0.2);
        f.properties._html = st.html || f.properties.codigo_norm;
      } else {
        f.properties._fill = "#CBD5E1";
        f.properties._op   = 0.14;
        f.properties._html = f.properties.codigo_norm;
      }
    }

    if (cellsGeojson) {
      for (let i = 0; i < cellsGeojson.features.length; i++) {
        const cf = cellsGeojson.features[i];
        const st = stylesByIdx[String(cf.properties.idx)];
        if (useCells && st && !st.dim && Array.isArray(st.cells) && st.cells.length > 0) {
          const dayTok = (st.cells[cf.properties.slot] || "").toLowerCase().trim();
          const col = DAY_COLORS[dayTok];
          if (col) {
            cf.properties._fill = col;
            cf.properties._op   = 0.84;
          } else {
            cf.properties._fill = "#CBD5E1";
            cf.properties._op   = 0.0;
          }
        } else {
          cf.properties._fill = "#CBD5E1";
          cf.properties._op   = 0.0;
        }
      }
      const srcCells = map.getSource("acp-kmz-cells");
      if (srcCells) srcCells.setData(cellsGeojson);
    }

    lastFocusSigM1 = fitMapToIdxs(map, baseGeojson, payload.focus_idxs, lastFocusSigM1);
    const src = map.getSource("acp-kmz");
    if (src) src.setData(baseGeojson);

    updateGroupOverlay(payload.group_overlay || null);

    const leg = document.getElementById("acp-ml-legend");
    if (leg && payload.legend) {
      if (payload.legend.type === "days") {
        const items = payload.legend.items.map(it =>
          `<div style="display:flex;align-items:center;gap:6px;margin-top:2px;">
            <span style="width:10px;height:10px;border-radius:2px;background:${it.color};display:inline-block;"></span>
            <span>${it.label}</span>
          </div>`
        ).join("");
        leg.innerHTML = `<div style="font-weight:700;margin-bottom:4px;color:#0F172A;">${payload.legend.title}</div>${items}`;
      } else {
        const grad = `linear-gradient(90deg, ${payload.legend.colors.join(", ")})`;
        leg.innerHTML = `
          <div style="font-weight:700;margin-bottom:4px;color:#0F172A;">${payload.legend.title}</div>
          <div style="width:140px;height:8px;border-radius:99px;background:${grad};margin:4px 0;"></div>
          <div style="display:flex;justify-content:space-between;color:#64748B;font-variant-numeric:tabular-nums;">
            <span>${payload.legend.min}</span><span>${payload.legend.max}</span>
          </div>`;
      }
    }

    const dt = (performance.now() - t0).toFixed(1);
    const bEl = document.getElementById("acp-ml-bench");
    if (bEl) bEl.innerHTML = `Render WebGL (10% franjas): <strong>${dt} ms</strong>`;
  }

  function addModuleOverlay() {
    if (!map || !modulosGeojson || map.getSource("acp-modulos")) return;
    map.addSource("acp-modulos", { type: "geojson", data: modulosGeojson });

    // Sombreado suave por módulo debajo de las válvulas
    map.addLayer({
      id: "acp-modulos-fill",
      type: "fill",
      source: "acp-modulos",
      layout: { visibility: showModulos ? "visible" : "none" },
      paint: {
        "fill-color": ["coalesce", ["get", "mod_color"], "#FFFFFF"],
        "fill-opacity": 0.16
      }
    }, "acp-kmz-fill");

    // Borde perimetral nítido por módulo sobre las válvulas
    map.addLayer({
      id: "acp-modulos-line",
      type: "line",
      source: "acp-modulos",
      layout: { visibility: showModulos ? "visible" : "none" },
      paint: {
        "line-color": "#0F172A",
        "line-width": 2.4,
        "line-opacity": 0.85
      }
    });

    map.addLayer({
      id: "acp-modulos-line-inner",
      type: "line",
      source: "acp-modulos",
      layout: { visibility: showModulos ? "visible" : "none" },
      paint: {
        "line-color": "#FFFFFF",
        "line-width": 1.0,
        "line-opacity": 0.9,
        "line-dasharray": [3, 2]
      }
    });
  }

  function addModuleLabels(lblGj) {
    if (!map || !lblGj || !lblGj.features) return;
    modLabelsMarkers.forEach(m => m.remove());
    modLabelsMarkers = [];
    for (let i = 0; i < lblGj.features.length; i++) {
      const f = lblGj.features[i];
      if (!f.geometry || f.geometry.type !== "Point") continue;
      const el = document.createElement("div");
      el.className = "acp-mod-label";
      el.textContent = f.properties.label || ("M" + f.properties.Modulo);
      el.style.cssText = "pointer-events:none;font-family:Inter,sans-serif;font-size:11px;font-weight:700;color:rgba(15,23,42,0.92);background:rgba(255,255,255,0.46);backdrop-filter:blur(2px);border:1px solid rgba(15,23,42,0.18);border-radius:5px;padding:1px 5px;text-shadow:0 0 3px rgba(255,255,255,0.8);display:" + (showModulos ? "block" : "none") + ";";
      const mk = new maplibregl.Marker({ element: el, anchor: "center" })
        .setLngLat(f.geometry.coordinates)
        .addTo(map);
      modLabelsMarkers.push(mk);
    }
  }

  function layoutGroupLabelsNoOverlap() {
    if (!map || groupLabelsMarkers.length === 0) return;
    const placed = [];
    const pad = 4;
    for (let i = 0; i < groupLabelsMarkers.length; i++) {
      const m = groupLabelsMarkers[i];
      const el = m.getElement();
      if (!el) continue;
      el.style.visibility = "hidden";
      el.style.display = "block";
      const r = el.getBoundingClientRect();
      if (r.width === 0 || r.height === 0) continue;
      let hit = false;
      for (let j = 0; j < placed.length; j++) {
        const p = placed[j];
        if (!(r.right + pad < p.left || r.left - pad > p.right || r.bottom + pad < p.top || r.top - pad > p.bottom)) {
          hit = true;
          break;
        }
      }
      if (hit) {
        el.style.display = "none";
      } else {
        el.style.visibility = "visible";
        placed.push(r);
      }
    }
  }

  function updateGroupOverlay(groupOverlay) {
    if (!map || !mapReady) return;
    groupLabelsMarkers.forEach(m => m.remove());
    groupLabelsMarkers = [];

    const hasPolys = !!(groupOverlay && groupOverlay.polys && Array.isArray(groupOverlay.polys.features) && groupOverlay.polys.features.length > 0);
    const hasLabels = !!(groupOverlay && Array.isArray(groupOverlay.labels) && groupOverlay.labels.length > 0);
    const hasGrp = hasPolys || hasLabels;
    isGroupedMode = hasGrp;

    const srcGrp = map.getSource("acp-group-poly");
    if (srcGrp) {
      srcGrp.setData(hasPolys ? groupOverlay.polys : { type: "FeatureCollection", features: [] });
    }
    ["acp-group-line", "acp-group-line-inner"].forEach(lid => {
      if (map.getLayer(lid)) map.setLayoutProperty(lid, "visibility", hasPolys ? "visible" : "none");
    });

    // Suavizar bordes internos de válvulas cuando está agrupado para que cada bloque se lea como una macro-zona
    if (map.getLayer("acp-kmz-line")) {
      map.setPaintProperty("acp-kmz-line", "line-opacity", hasPolys ? 0.16 : (hasLabels ? 0.45 : 0.72));
    }

    // Ocultar módulos estáticos cuando hay agrupación dinámica (para evitar doble etiqueta); restaurar al volver a válvula/ruta
    const showModEff = !hasGrp && showModulos;
    ["acp-modulos-fill", "acp-modulos-line", "acp-modulos-line-inner"].forEach(lid => {
      if (map.getLayer(lid)) map.setLayoutProperty(lid, "visibility", showModEff ? "visible" : "none");
    });
    modLabelsMarkers.forEach(m => {
      const el = m.getElement();
      if (el) el.style.display = showModEff ? "block" : "none";
    });

    if (hasGrp && Array.isArray(groupOverlay.labels)) {
      const nLbl = groupOverlay.labels.length;
      const isCompact = nLbl > 14;
      const isMicro   = nLbl > 40;
      const tSize = isMicro ? "8.5px" : (isCompact ? "9.5px" : "10.5px");
      const vSize = isMicro ? "8.5px" : (isCompact ? "9px"   : "10px");
      const padCss = isMicro ? "2px 5px" : (isCompact ? "2px 6px" : "3px 7px");

      for (let i = 0; i < nLbl; i++) {
        const lb = groupOverlay.labels[i];
        if (!lb || typeof lb.lng !== "number" || typeof lb.lat !== "number") continue;
        const el = document.createElement("div");
        el.className = "acp-grp-label";
        el.style.cssText = "pointer-events:none;font-family:Inter,sans-serif;text-align:center;line-height:1.15;color:#0F172A;background:rgba(255,255,255,0.88);backdrop-filter:blur(4px);-webkit-backdrop-filter:blur(4px);border:1px solid rgba(15,23,42,0.20);border-radius:7px;padding:" + padCss + ";box-shadow:0 2px 8px rgba(15,23,42,0.14);white-space:nowrap;";
        const titleDiv = document.createElement("div");
        titleDiv.style.cssText = "font-size:" + tSize + ";font-weight:700;letter-spacing:-0.01em;";
        titleDiv.textContent = lb.name || "";
        el.appendChild(titleDiv);
        if (lb.val_txt) {
          const valDiv = document.createElement("div");
          valDiv.style.cssText = "font-size:" + vSize + ";font-weight:800;color:#0369A1;font-variant-numeric:tabular-nums;margin-top:1px;";
          valDiv.textContent = lb.val_txt;
          el.appendChild(valDiv);
        }
        const mk = new maplibregl.Marker({ element: el, anchor: "center" })
          .setLngLat([lb.lng, lb.lat])
          .addTo(map);
        groupLabelsMarkers.push(mk);
      }
      requestAnimationFrame(layoutGroupLabelsNoOverlap);
    }
  }

  function addKmzLayers() {
    if (!map || !baseGeojson) return;
    if (map.getSource("acp-kmz")) return;

    map.addSource("acp-kmz", { type: "geojson", data: baseGeojson, promoteId: "idx" });
    map.addSource("acp-kmz-cells", { type: "geojson", data: cellsGeojson });
    map.addSource("acp-group-poly", { type: "geojson", data: { type: "FeatureCollection", features: [] } });

    map.addLayer({
      id: "acp-kmz-fill",
      type: "fill",
      source: "acp-kmz",
      paint: {
        "fill-color": ["coalesce", ["get", "_fill"], "#CBD5E1"],
        "fill-opacity": ["coalesce", ["get", "_op"], 0.18]
      }
    });

    map.addLayer({
      id: "acp-kmz-cells-fill",
      type: "fill",
      source: "acp-kmz-cells",
      paint: {
        "fill-color": ["coalesce", ["get", "_fill"], "#CBD5E1"],
        "fill-opacity": ["coalesce", ["get", "_op"], 0]
      }
    });

    map.addLayer({
      id: "acp-kmz-line",
      type: "line",
      source: "acp-kmz",
      paint: {
        "line-color": [
          "case",
          ["boolean", ["feature-state", "hover"], false], "#0F172A",
          "rgba(255,255,255,0.82)"
        ],
        "line-width": [
          "case",
          ["boolean", ["feature-state", "hover"], false], 2.2,
          0.75
        ]
      }
    });

    // Borde perimetral dinámico por agrupación (Programa Comercial / Breeder / Módulo / Turno / Variedad)
    map.addLayer({
      id: "acp-group-line",
      type: "line",
      source: "acp-group-poly",
      layout: { visibility: "none" },
      paint: {
        "line-color": "#0F172A",
        "line-width": 2.8,
        "line-opacity": 0.90
      }
    });

    map.addLayer({
      id: "acp-group-line-inner",
      type: "line",
      source: "acp-group-poly",
      layout: { visibility: "none" },
      paint: {
        "line-color": "#FFFFFF",
        "line-width": 1.15,
        "line-opacity": 0.92,
        "line-dasharray": [4, 2]
      }
    });

    if (modulosGeojson) addModuleOverlay();
    if (pendingPayload) applyColorsAndLegend(pendingPayload);
  }

  function initMap() {
    const container = document.getElementById("acp-maplibre-el");
    if (!container || map) return;

    map = new maplibregl.Map({
      container: "acp-maplibre-el",
      style: SAT_STYLE,
      center: [-79.559, -7.026],
      zoom: 12.55,
      bearing: BEARING_POLIGONOS,
      pitch: 0,
      attributionControl: false
    });

    map.addControl(new maplibregl.NavigationControl({ showCompass: true, visualizePitch: false }), "top-left");
    map.on("rotate", function() { syncBearingInput(map.getBearing()); });
    map.on("zoomend", function() { layoutGroupLabelsNoOverlap(); });
    map.on("moveend", function() { layoutGroupLabelsNoOverlap(); });

    const tip = document.getElementById("acp-ml-tooltip");

    map.on("load", function() {
      mapReady = true;
      syncBearingInput(BEARING_POLIGONOS);
      Promise.all([
        fetch("assets/kmz_wgs84.geojson").then(r => r.json()),
        fetch("assets/kmz_modulos.geojson").then(r => r.json()).catch(() => null),
        fetch("assets/kmz_modulos_labels.geojson").then(r => r.json()).catch(() => null)
      ]).then(([gj, modGj, lblGj]) => {
        baseGeojson = gj;
        cellsGeojson = buildCellsGeojson(gj);
        modulosGeojson = modGj;
        addKmzLayers();
        if (lblGj) addModuleLabels(lblGj);
      }).catch(err => console.error("Error cargando GeoJSON KMZ:", err));
    });

    map.on("mousemove", "acp-kmz-fill", function(e) {
      if (!e.features || !e.features.length) return;
      map.getCanvas().style.cursor = "pointer";
      const f = e.features[0];
      const idx = f.properties.idx;
      if (hoverIdx !== null && hoverIdx !== idx) {
        map.setFeatureState({ source: "acp-kmz", id: hoverIdx }, { hover: false });
      }
      hoverIdx = idx;
      map.setFeatureState({ source: "acp-kmz", id: idx }, { hover: true });

      if (tip) {
        tip.innerHTML = f.properties._html || f.properties.codigo_norm;
        tip.style.display = "block";
        const rect = container.getBoundingClientRect();
        tip.style.left = Math.min(rect.width - 260, e.point.x + 14) + "px";
        tip.style.top = Math.max(8, e.point.y - 10) + "px";
      }
    });

    map.on("mouseleave", "acp-kmz-fill", function() {
      map.getCanvas().style.cursor = "";
      if (hoverIdx !== null) {
        map.setFeatureState({ source: "acp-kmz", id: hoverIdx }, { hover: false });
        hoverIdx = null;
      }
      if (tip) tip.style.display = "none";
    });

    map.on("click", "acp-kmz-fill", function(e) {
      if (!e.features || !e.features.length) return;
      const f = e.features[0];
      focusValveWithModuleView(map, baseGeojson, f);
      if (f.properties.codigo_norm && typeof window.acpOnValveClick === "function") {
        window.acpOnValveClick(f.properties.codigo_norm);
      }
    });
  }

  window.acpSetBearing = function(deg) {
    if (!map) return;
    const val = Number(deg);
    if (!isFinite(val)) return;
    map.easeTo({ bearing: val, duration: 220 });
    syncBearingInput(val);
  };

  window.acpStepBearing = function(delta) {
    if (!map) return;
    const next = Math.round(map.getBearing() + delta);
    map.easeTo({ bearing: next, duration: 180 });
    syncBearingInput(next);
  };

  window.acpToggleModulos = function() {
    showModulos = !showModulos;
    const vis = showModulos ? "visible" : "none";
    ["acp-modulos-fill", "acp-modulos-line", "acp-modulos-line-inner"].forEach(id => {
      if (map && map.getLayer(id)) map.setLayoutProperty(id, "visibility", vis);
    });
    modLabelsMarkers.forEach(mk => {
      mk.getElement().style.display = showModulos ? "block" : "none";
    });
    const btn = document.getElementById("btn-ml-mods");
    if (btn) btn.style.opacity = showModulos ? "1" : "0.55";
  };

  let showSat = true;
  window.acpToggleSatelite = function() {
    showSat = !showSat;
    if (map && map.getLayer("bg-raster")) {
      map.setLayoutProperty("bg-raster", "visibility", showSat ? "visible" : "none");
    }
    const wrap = document.getElementById("acp-maplibre-wrap");
    if (wrap) wrap.style.background = showSat ? "#0B1220" : "#F8FAFC";
    const btn = document.getElementById("btn-ml-sat");
    if (btn) btn.textContent = showSat ? "Satélite" : "Polígonos";
  };

  window.acpRecenterMap = function() {
    if (!map) return;
    map.easeTo({ center: [-79.559, -7.026], zoom: 12.55, bearing: BEARING_POLIGONOS, duration: 400 });
    syncBearingInput(BEARING_POLIGONOS);
  };

  function toggleMapFullscreen(wrapId, btnId, mapGetter) {
    const wrap = document.getElementById(wrapId);
    const btn  = document.getElementById(btnId);
    if (!wrap) return;

    const nativeFsEl = document.fullscreenElement || document.webkitFullscreenElement;
    const isPseudo   = wrap.classList.contains("kmz-pseudo-fs");

    if (nativeFsEl === wrap) {
      if (document.exitFullscreen) document.exitFullscreen();
      else if (document.webkitExitFullscreen) document.webkitExitFullscreen();
      return;
    }
    if (isPseudo) {
      wrap.classList.remove("kmz-pseudo-fs");
      if (wrap.__origParent) {
        if (wrap.__origNext && wrap.__origNext.parentNode === wrap.__origParent) {
          wrap.__origParent.insertBefore(wrap, wrap.__origNext);
        } else {
          wrap.__origParent.appendChild(wrap);
        }
        wrap.__origParent = null;
        wrap.__origNext = null;
      }
      document.documentElement.classList.remove("acp-fs-lock");
      document.body.classList.remove("acp-fs-lock");
      if (btn) btn.textContent = "Pantalla completa";
      setTimeout(() => { const m = mapGetter(); if (m) m.resize(); }, 80);
      return;
    }

    const enterPseudo = () => {
      // Mover temporalmente a document.body para escapar cualquier stacking context (transform/animation de .surface-card)
      if (!wrap.__origParent) {
        wrap.__origParent = wrap.parentNode;
        wrap.__origNext   = wrap.nextSibling;
      }
      document.body.appendChild(wrap);
      wrap.classList.add("kmz-pseudo-fs");
      document.documentElement.classList.add("acp-fs-lock");
      document.body.classList.add("acp-fs-lock");
      if (btn) btn.textContent = "Salir";
      setTimeout(() => { const m = mapGetter(); if (m) m.resize(); }, 90);
      setTimeout(() => { const m = mapGetter(); if (m) m.resize(); }, 280);
    };

    const isIOS = /iPad|iPhone|iPod/.test(navigator.userAgent) ||
                  (navigator.platform === "MacIntel" && navigator.maxTouchPoints > 1);
    if (isIOS) {
      enterPseudo();
      return;
    }

    const req = wrap.requestFullscreen || wrap.webkitRequestFullscreen;
    if (req) {
      try {
        const res = req.call(wrap);
        if (res && typeof res.catch === "function") {
          res.catch(() => enterPseudo());
        }
      } catch (e) {
        enterPseudo();
      }
    } else {
      enterPseudo();
    }
  }

  window.acpToggleFullscreen = function() {
    toggleMapFullscreen("acp-maplibre-wrap", "btn-ml-fs", () => map);
  };

  document.addEventListener("keydown", function(ev) {
    if (ev.key === "Escape") {
      ["acp-maplibre-wrap", "eval-maplibre-wrap"].forEach(function(id, i) {
        const w = document.getElementById(id);
        if (w && w.classList.contains("kmz-pseudo-fs")) {
          toggleMapFullscreen(id, i === 0 ? "btn-ml-fs" : "btn-eval-fs", () => (i === 0 ? map : mapEval));
        }
      });
    }
  });

  document.addEventListener("fullscreenchange", function() {
    const btn = document.getElementById("btn-ml-fs");
    if (btn) btn.textContent = (document.fullscreenElement || document.webkitFullscreenElement) ? "Salir" : "Pantalla completa";
    setTimeout(() => { if (map) map.resize(); }, 120);
  });

  window.acpMapLibreUpdate = function(payload) {
    pendingPayload = payload;
    if (!map) initMap();
    if (mapReady && baseGeojson) applyColorsAndLegend(payload);
  };

  // ============================================================================
  // SEGUNDA INSTANCIA WEBG MAP PARA EVALUACIONES (CONTEO DE FRUTA)
  // ============================================================================
  let mapEval = null;
  let evalGeojson = null;
  let evalModMarkers = [];
  let evalShowMods = true;
  let evalPending = null;
  let evalReady = false;
  let evalHoverIdx = null;
  let lastFocusSigM2 = "";

  function syncEvalBearingInput(deg) {
    const norm = ((Math.round(deg) % 360) + 360) % 360;
    const inp = document.getElementById("eval-deg-input") || document.getElementById("eval-ml-deg-input");
    if (inp && document.activeElement !== inp) inp.value = norm;
  }

  function applyEvalPayload(payload) {
    if (!mapEval || !evalReady || !evalGeojson || !payload) return;
    const stylesByIdx = payload.styles || {};
    for (let i = 0; i < evalGeojson.features.length; i++) {
      const f = evalGeojson.features[i];
      const st = stylesByIdx[String(f.properties.idx)];
      if (st && !st.hide) {
        f.properties._fill = st.fill || "#CBD5E1";
        f.properties._op   = st.op !== undefined ? st.op : 0.84;
        f.properties._hide = 0;
        f.properties._html = st.html || f.properties.codigo_norm;
      } else {
        f.properties._fill = "#CBD5E1";
        f.properties._op   = 0.0;
        f.properties._hide = 1;
        f.properties._html = "";
      }
    }
    lastFocusSigM2 = fitMapToIdxs(mapEval, evalGeojson, payload.focus_idxs, lastFocusSigM2);
    const src = mapEval.getSource("eval-kmz");
    if (src) src.setData(evalGeojson);

    const leg = document.getElementById("eval-ml-legend");
    if (leg && payload.legend) {
      if (payload.legend.type === "cats" || payload.legend.type === "days") {
        const items = (payload.legend.items || []).map(it => {
          const bdr = it.border ? `border:1px solid ${it.border};` : "";
          return `<div style="display:flex;align-items:center;gap:6px;margin-top:2px;">
            <span style="width:10px;height:10px;border-radius:2px;background:${it.color};${bdr}display:inline-block;"></span>
            <span>${it.label}</span>
          </div>`;
        }).join("");
        leg.innerHTML = `<div style="font-weight:700;margin-bottom:4px;color:#0F172A;">${payload.legend.title}</div>${items}`;
      } else {
        const grad = `linear-gradient(90deg, ${payload.legend.colors.join(", ")})`;
        leg.innerHTML = `
          <div style="font-weight:700;margin-bottom:4px;color:#0F172A;">${payload.legend.title}</div>
          <div style="width:140px;height:8px;border-radius:99px;background:${grad};margin:4px 0;"></div>
          <div style="display:flex;justify-content:space-between;color:#64748B;font-variant-numeric:tabular-nums;">
            <span>${payload.legend.min}</span><span>${payload.legend.max}</span>
          </div>`;
      }
    }
  }

  function initEvalMap() {
    const container = document.getElementById("eval-maplibre-el");
    if (!container || mapEval) return;

    mapEval = new maplibregl.Map({
      container: "eval-maplibre-el",
      style: SAT_STYLE,
      center: [-79.559, -7.026],
      zoom: 12.55,
      bearing: BEARING_POLIGONOS,
      pitch: 0,
      attributionControl: false
    });
    mapEval.addControl(new maplibregl.NavigationControl({ showCompass: true, visualizePitch: false }), "top-left");
    mapEval.on("rotate", function() { syncEvalBearingInput(mapEval.getBearing()); });

    const tip = document.getElementById("eval-ml-tooltip");

    mapEval.on("load", function() {
      evalReady = true;
      syncEvalBearingInput(BEARING_POLIGONOS);
      Promise.all([
        fetch("assets/kmz_wgs84.geojson").then(r => r.json()),
        fetch("assets/kmz_modulos.geojson").then(r => r.json()).catch(() => null),
        fetch("assets/kmz_modulos_labels.geojson").then(r => r.json()).catch(() => null)
      ]).then(([gj, modGj, lblGj]) => {
        evalGeojson = gj;
        mapEval.addSource("eval-kmz", { type: "geojson", data: evalGeojson, promoteId: "idx" });
        mapEval.addLayer({
          id: "eval-kmz-fill",
          type: "fill",
          source: "eval-kmz",
          paint: {
            "fill-color": ["coalesce", ["get", "_fill"], "#CBD5E1"],
            "fill-opacity": ["coalesce", ["get", "_op"], 0.2]
          }
        });
        mapEval.addLayer({
          id: "eval-kmz-line",
          type: "line",
          source: "eval-kmz",
          paint: {
            "line-color": [
              "case",
              ["boolean", ["feature-state", "hover"], false], "#0F172A",
              ["==", ["get", "_fill"], "#F1F5F9"], "#64748B",
              "rgba(255,255,255,0.82)"
            ],
            "line-width": ["case", ["boolean", ["feature-state", "hover"], false], 2.2, 0.85],
            "line-opacity": ["case", ["==", ["get", "_hide"], 1], 0, 0.9]
          }
        });
        if (modGj) {
          mapEval.addSource("eval-modulos", { type: "geojson", data: modGj });
          mapEval.addLayer({
            id: "eval-modulos-fill",
            type: "fill",
            source: "eval-modulos",
            layout: { visibility: evalShowMods ? "visible" : "none" },
            paint: {
              "fill-color": ["coalesce", ["get", "mod_color"], "#FFFFFF"],
              "fill-opacity": 0.16
            }
          }, "eval-kmz-fill");
          mapEval.addLayer({
            id: "eval-modulos-line",
            type: "line",
            source: "eval-modulos",
            layout: { visibility: evalShowMods ? "visible" : "none" },
            paint: { "line-color": "#0F172A", "line-width": 2.4, "line-opacity": 0.85 }
          });
          mapEval.addLayer({
            id: "eval-modulos-line-inner",
            type: "line",
            source: "eval-modulos",
            layout: { visibility: evalShowMods ? "visible" : "none" },
            paint: { "line-color": "#FFFFFF", "line-width": 1.0, "line-opacity": 0.9, "line-dasharray": [3, 2] }
          });
        }
        if (lblGj && lblGj.features) {
          lblGj.features.forEach(f => {
            if (!f.geometry || f.geometry.type !== "Point") return;
            const el = document.createElement("div");
            el.textContent = f.properties.label || ("M" + f.properties.Modulo);
            el.style.cssText = "pointer-events:none;font-family:Inter,sans-serif;font-size:11px;font-weight:700;color:rgba(15,23,42,0.92);background:rgba(255,255,255,0.46);backdrop-filter:blur(2px);border:1px solid rgba(15,23,42,0.18);border-radius:5px;padding:1px 5px;";
            evalModMarkers.push(new maplibregl.Marker({ element: el, anchor: "center" }).setLngLat(f.geometry.coordinates).addTo(mapEval));
          });
        }
        if (evalPending) applyEvalPayload(evalPending);
      });
    });

    mapEval.on("mousemove", "eval-kmz-fill", function(e) {
      if (!e.features || !e.features.length) return;
      const f = e.features[0];
      if (f.properties._hide === 1) {
        mapEval.getCanvas().style.cursor = "";
        if (evalHoverIdx !== null) {
          mapEval.setFeatureState({ source: "eval-kmz", id: evalHoverIdx }, { hover: false });
          evalHoverIdx = null;
        }
        if (tip) tip.style.display = "none";
        return;
      }
      mapEval.getCanvas().style.cursor = "pointer";
      const idx = f.properties.idx;
      if (evalHoverIdx !== null && evalHoverIdx !== idx) {
        mapEval.setFeatureState({ source: "eval-kmz", id: evalHoverIdx }, { hover: false });
      }
      evalHoverIdx = idx;
      mapEval.setFeatureState({ source: "eval-kmz", id: idx }, { hover: true });
      if (tip) {
        tip.innerHTML = f.properties._html || f.properties.codigo_norm;
        tip.style.display = "block";
        const rect = container.getBoundingClientRect();
        tip.style.left = Math.min(rect.width - 280, e.point.x + 14) + "px";
        tip.style.top = Math.max(8, e.point.y - 10) + "px";
      }
    });

    mapEval.on("mouseleave", "eval-kmz-fill", function() {
      mapEval.getCanvas().style.cursor = "";
      if (evalHoverIdx !== null) {
        mapEval.setFeatureState({ source: "eval-kmz", id: evalHoverIdx }, { hover: false });
        evalHoverIdx = null;
      }
      if (tip) tip.style.display = "none";
    });

    mapEval.on("click", "eval-kmz-fill", function(e) {
      if (!e.features || !e.features.length) return;
      const f = e.features[0];
      if (f.properties._hide === 1) return;
      focusValveWithModuleView(mapEval, evalGeojson, f);
    });
  }

  window.acpSetEvalBearing = function(deg) {
    if (!mapEval) return;
    const val = Number(deg);
    if (!isFinite(val)) return;
    mapEval.easeTo({ bearing: val, duration: 220 });
    syncEvalBearingInput(val);
  };

  window.acpStepEvalBearing = function(delta) {
    if (!mapEval) return;
    const next = Math.round(mapEval.getBearing() + delta);
    mapEval.easeTo({ bearing: next, duration: 180 });
    syncEvalBearingInput(next);
  };

  window.acpToggleEvalModulos = function() {
    evalShowMods = !evalShowMods;
    const vis = evalShowMods ? "visible" : "none";
    ["eval-modulos-fill", "eval-modulos-line", "eval-modulos-line-inner"].forEach(id => {
      if (mapEval && mapEval.getLayer(id)) mapEval.setLayoutProperty(id, "visibility", vis);
    });
    evalModMarkers.forEach(mk => {
      mk.getElement().style.display = evalShowMods ? "block" : "none";
    });
    const btn = document.getElementById("btn-eval-mods");
    if (btn) btn.style.opacity = evalShowMods ? "1" : "0.55";
  };

  let showEvalSat = true;
  window.acpToggleEvalSatelite = function() {
    showEvalSat = !showEvalSat;
    if (mapEval && mapEval.getLayer("bg-raster")) {
      mapEval.setLayoutProperty("bg-raster", "visibility", showEvalSat ? "visible" : "none");
    }
    const wrap = document.getElementById("eval-maplibre-wrap");
    if (wrap) wrap.style.background = showEvalSat ? "#0B1220" : "#F8FAFC";
    const btn = document.getElementById("btn-eval-sat");
    if (btn) btn.textContent = showEvalSat ? "Satélite" : "Polígonos";
  };

  window.acpToggleEvalFullscreen = function() {
    toggleMapFullscreen("eval-maplibre-wrap", "btn-eval-fs", () => mapEval);
  };

  window.acpRecenterEvalMap = function() {
    if (!mapEval) return;
    mapEval.easeTo({ center: [-79.559, -7.026], zoom: 12.55, bearing: BEARING_POLIGONOS, duration: 380 });
    syncEvalBearingInput(BEARING_POLIGONOS);
  };

  // Aliases usados directamente por los botones HTML del mapa de Evaluaciones
  window.evalSetBearing = window.acpSetEvalBearing;
  window.evalStepBearing = window.acpStepEvalBearing;
  window.evalToggleModulos = window.acpToggleEvalModulos;
  window.evalToggleSatelite = window.acpToggleEvalSatelite;
  window.evalToggleFullscreen = window.acpToggleEvalFullscreen;
  window.evalRecenterMap = window.acpRecenterEvalMap;

  window.acpResizeMaps = function() {
    setTimeout(() => {
      if (map) map.resize();
      if (mapEval) mapEval.resize();
    }, 140);
  };

  // Control del Sidebar Hamburguesa con microanimaciones
  window.acpToggleSidebar = function(forceState) {
    const btn = document.getElementById("acp-hb-btn");
    const drawer = document.getElementById("acp-sb-drawer");
    const backdrop = document.getElementById("acp-sb-backdrop");
    if (!drawer) return;
    const willOpen = forceState !== undefined ? forceState : !drawer.classList.contains("is-open");
    drawer.classList.toggle("is-open", willOpen);
    if (backdrop) backdrop.classList.toggle("is-open", willOpen);
    if (btn) btn.classList.toggle("is-open", willOpen);
  };

  window.acpSelectSection = function(sec) {
    document.querySelectorAll(".acp-sb-item").forEach(el => {
      el.classList.toggle("is-active", el.dataset.sec === sec);
    });
    acpToggleSidebar(false);
    if (typeof window.acpOnSectionChange === "function") {
      window.acpOnSectionChange(sec);
    }
    if (sec === "evaluaciones") {
      setTimeout(() => {
        if (!mapEval) initEvalMap();
        else mapEval.resize();
      }, 150);
    } else {
      setTimeout(() => { if (map) map.resize(); }, 150);
    }
  };

  window.evalMapLibreUpdate = function(payload) {
    evalPending = payload;
    if (!mapEval && document.getElementById("eval-maplibre-el")) initEvalMap();
    if (evalReady && evalGeojson) applyEvalPayload(payload);
  };

  document.addEventListener("fullscreenchange", function() {
    const btnEvalFs = document.getElementById("btn-eval-fs");
    if (btnEvalFs) btnEvalFs.textContent = document.fullscreenElement ? "Salir" : "Pantalla completa";
    setTimeout(() => {
      if (map) map.resize();
      if (mapEval) mapEval.resize();
    }, 120);
  });

  document.addEventListener("DOMContentLoaded", function() {
    setTimeout(initMap, 120);
  });
})();
