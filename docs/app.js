/* Air pollution in Syria's war — data explorer.
   Data files are produced by analysis/16_website_data.R. */
(function () {
  "use strict";

  const PATHWAY_COLS = {
    "Fire": "#D55E00", "Transportation": "#0072B2", "Oil / energy": "#CC79A7",
    "Essential service disruptions": "#009E73", "Industrial activity": "#E69F00"
  };
  const SEQ = ["#0d0887", "#5c01a6", "#9c179e", "#cc4778", "#ed7953", "#fdb42f", "#f0f921"];
  const DIV = ["#2166ac", "#67a9cf", "#d1e5f0", "#f7f7f7", "#fddbc7", "#ef8a62", "#b2182b"];
  const DIVERGING_VARS = new Set(["pm25_anomaly"]);
  const PHASE_LABEL = { early: "Early conflict (Mar 2011–2013)", frag: "Fragmentation / ISIS (2014–2016)",
                        recon: "Reconsolidation (2017–2019)", post2020: "Post-2020 (2020–2024)" };
  const START_MONTH = "2014-02";
  const SYRIA_BOUNDS = [[35.6, 32.25], [42.45, 37.4]];

  const $ = (id) => document.getElementById(id);
  const css = (name) => getComputedStyle(document.documentElement).getPropertyValue(name).trim();
  const fmt = (v, d = 1) => (v === null || v === undefined || !isFinite(v)) ? "—" : Number(v).toFixed(d);
  const fmtSigned = (v, d = 1) => (v === null || v === undefined || !isFinite(v)) ? "—" : (v > 0 ? "+" : "") + Number(v).toFixed(d);

  const state = { varKey: "pm25_anomaly", mode: "month", phase: "early", t: 0, district: null, caseId: null,
                  playing: false, timer: null, extrude: false };
  let D = null, GEO = null, CASES = [], ACUTE = {}, PHASES = {}, map = null, tsChart = null, acuteChart = null;
  let domain = {}, hoverPopup = null;

  Promise.all([
    fetch("data/monthly.json").then((r) => r.json()),
    fetch("data/districts.geojson").then((r) => r.json()),
    fetch("data/cases.json").then((r) => r.json()),
    fetch("data/acute_daily.json").then((r) => r.json()),
    fetch("data/phases.json").then((r) => r.json())
  ]).then(([monthly, geo, cases, acute, phases]) => {
    D = monthly; GEO = geo; CASES = cases;
    acute.forEach((a) => { ACUTE[a.id] = a; });
    phases.forEach((p) => { PHASES[p.district] = p; });
    D.index = {}; D.districts.forEach((d, i) => { D.index[d] = i; });
    init();
  }).catch((e) => {
    $("detailTitle").textContent = "Could not load data";
    $("detailSub").textContent = String(e);
  });

  // ---------- scales ----------
  function quantile(sorted, q) {
    if (!sorted.length) return 0;
    const pos = (sorted.length - 1) * q, lo = Math.floor(pos), hi = Math.ceil(pos);
    return sorted[lo] + (sorted[hi] - sorted[lo]) * (pos - lo);
  }
  function computeDomain(key) {
    if (domain[key]) return domain[key];
    let vals = [];
    if (key === "__phase") { Object.values(PHASES).forEach((p) => ["early", "frag", "recon", "post2020"].forEach((k) => vals.push(p[k]))); }
    else D.series[key].forEach((s) => s.forEach((v) => { if (v !== null) vals.push(v); }));
    vals = vals.filter((v) => v !== null && isFinite(v)).sort((a, b) => a - b);
    let lo = quantile(vals, 0.02), hi = quantile(vals, 0.98);
    const diverging = key === "__phase" || DIVERGING_VARS.has(key);
    if (diverging) { const m = Math.max(Math.abs(lo), Math.abs(hi)); lo = -m; hi = m; }
    if (hi === lo) hi = lo + 1;
    domain[key] = { lo, hi, diverging };
    return domain[key];
  }
  function colorExpr(dom) {
    const pal = dom.diverging ? DIV : SEQ, stops = [];
    pal.forEach((c, i) => { stops.push(dom.lo + (dom.hi - dom.lo) * i / (pal.length - 1), c); });
    return ["case", ["==", ["typeof", ["feature-state", "v"]], "number"],
            ["interpolate", ["linear"], ["feature-state", "v"], ...stops], css("--line") || "#ddd"];
  }
  function currentKey() { return state.mode === "phase" ? "__phase" : state.varKey; }
  function valueFor(district) {
    if (state.mode === "phase") { const p = PHASES[district]; return p ? p[state.phase] : null; }
    const i = D.index[district]; if (i === undefined) return null;
    return D.series[state.varKey][i][state.t];
  }
  function labelFor() {
    return state.mode === "phase" ? "PM2.5 change vs pre-conflict mean (µg/m³), " + PHASE_LABEL[state.phase]
                                  : D.vars[state.varKey].label;
  }

  // ---------- init ----------
  function init() {
    const sel = $("varSelect");
    Object.entries(D.vars).forEach(([k, v]) => {
      const o = document.createElement("option"); o.value = k; o.textContent = v.label; sel.appendChild(o);
    });
    sel.value = state.varKey;
    if (D.vars.ucdp_events) $("ucdpNote").hidden = false;
    const slider = $("monthSlider");
    slider.max = D.months.length - 1;
    state.t = Math.max(0, D.months.indexOf(START_MONTH));
    slider.value = state.t;

    sel.addEventListener("change", () => { state.varKey = sel.value; refresh(true); });
    slider.addEventListener("input", () => { state.t = +slider.value; refresh(false); });
    $("phaseSelect").addEventListener("change", (e) => { state.phase = e.target.value; refresh(true); });
    $("extrude").addEventListener("change", (e) => { state.extrude = e.target.checked; setExtrude(); });
    $("playBtn").addEventListener("click", togglePlay);
    document.querySelectorAll(".seg-btn").forEach((b) => b.addEventListener("click", () => {
      state.mode = b.dataset.mode;
      document.querySelectorAll(".seg-btn").forEach((x) => { const on = x === b; x.classList.toggle("active", on); x.setAttribute("aria-pressed", on); });
      document.querySelectorAll(".month-only").forEach((el) => { el.hidden = state.mode !== "month"; });
      document.querySelectorAll(".phase-only").forEach((el) => { el.hidden = state.mode !== "phase"; });
      $("varSelect").disabled = state.mode === "phase";
      if (state.mode === "phase" && state.playing) togglePlay();
      refresh(true);
    }));

    buildMap();
    buildCaseGrid();
  }

  function buildMap() {
    map = new maplibregl.Map({
      container: "map",
      style: { version: 8, sources: {}, layers: [{ id: "bg", type: "background", paint: { "background-color": css("--bg") || "#fbfaf7" } }] },
      bounds: SYRIA_BOUNDS, fitBoundsOptions: { padding: 12 }, attributionControl: false, maxPitch: 70
    });
    map.addControl(new maplibregl.NavigationControl({ showCompass: true }), "top-right");
    map.addControl(new maplibregl.AttributionControl({ customAttribution: "Boundaries: OCHA COD-AB" }));
    map.on("load", () => {
      map.addSource("districts", { type: "geojson", data: GEO, promoteId: "name" });
      map.addLayer({ id: "fill", type: "fill", source: "districts", paint: { "fill-color": "#ccc", "fill-opacity": 0.92 } });
      map.addLayer({ id: "extrusion", type: "fill-extrusion", source: "districts", layout: { visibility: "none" },
        paint: { "fill-extrusion-color": "#ccc", "fill-extrusion-height": ["coalesce", ["feature-state", "h"], 0], "fill-extrusion-opacity": 0.9 } });
      map.addLayer({ id: "line", type: "line", source: "districts", paint: { "line-color": "#ffffff", "line-width": 0.6, "line-opacity": 0.8 } });
      map.addLayer({ id: "selected", type: "line", source: "districts", filter: ["==", ["get", "name"], ""],
        paint: { "line-color": "#111", "line-width": 2.4 } });

      hoverPopup = new maplibregl.Popup({ closeButton: false, closeOnClick: false, offset: 8 });
      map.on("mousemove", "fill", (e) => {
        const f = e.features[0]; if (!f) return;
        map.getCanvas().style.cursor = "pointer";
        const v = valueFor(f.properties.name);
        hoverPopup.setLngLat(e.lngLat).setHTML("<strong>" + f.properties.name + "</strong><br>" + f.properties.governorate +
          "<br>" + (state.mode === "phase" ? PHASE_LABEL[state.phase] : D.months[state.t]) + ": " + fmt(v, digitsFor()))
          .addTo(map);
      });
      map.on("mouseleave", "fill", () => { map.getCanvas().style.cursor = ""; hoverPopup.remove(); });
      map.on("click", "fill", (e) => selectDistrict(e.features[0].properties.name, null));
      addCaseMarkers();
      refresh(true);
      selectCase("C3", true);
    });
  }
  function digitsFor() {
    if (state.mode === "phase") return 1;
    return { no2: 2, fire_pm25: 2, s5p_no2: 6, s5p_co: 4, fire_count: 0, frp: 0, ucdp_events: 0, ucdp_deaths: 0 }[state.varKey] ?? 1;
  }

  function setExtrude() {
    if (!map.getLayer("extrusion")) return;
    map.setLayoutProperty("extrusion", "visibility", state.extrude ? "visible" : "none");
    map.setLayoutProperty("fill", "visibility", state.extrude ? "none" : "visible");
    map.easeTo({ pitch: state.extrude ? 55 : 0, bearing: state.extrude ? -12 : 0, duration: 700 });
  }

  function refresh(scaleChanged) {
    if (!map || !map.getSource("districts")) return;
    const key = currentKey(), dom = computeDomain(key);
    if (scaleChanged) {
      const ce = colorExpr(dom);
      map.setPaintProperty("fill", "fill-color", ce);
      map.setPaintProperty("extrusion", "fill-extrusion-color", ce);
      drawLegend(dom);
    }
    D.districts.forEach((d) => {
      const v = valueFor(d);
      const h = (v === null || !isFinite(v)) ? 0 : Math.max(0, Math.min(1, (v - dom.lo) / (dom.hi - dom.lo))) * 90000 + 1500;
      map.setFeatureState({ source: "districts", id: d }, { v: (v === null ? null : v), h });
    });
    $("monthLabel").textContent = state.mode === "phase" ? "" : D.months[state.t];
    if (tsChart) tsChart.update("none");
    if (scaleChanged && state.district) renderDistrictChart();
  }

  function drawLegend(dom) {
    const pal = dom.diverging ? DIV : SEQ;
    $("legend").innerHTML = "<span>" + labelFor() + "</span>" +
      "<span>" + fmt(dom.lo, digitsFor()) + "</span>" +
      '<span class="bar" style="background:linear-gradient(90deg,' + pal.join(",") + ')"></span>' +
      "<span>" + fmt(dom.hi, digitsFor()) + "</span><span class='small'>(2nd–98th percentile; grey = no data)</span>";
  }

  function togglePlay() {
    state.playing = !state.playing;
    $("playBtn").textContent = state.playing ? "❚❚" : "▶";
    $("playBtn").setAttribute("aria-label", state.playing ? "Pause animation" : "Play animation");
    if (state.playing) {
      if (state.t >= D.months.length - 1) state.t = 0;
      state.timer = setInterval(() => {
        state.t += 1;
        if (state.t >= D.months.length - 1) { state.t = D.months.length - 1; togglePlay(); }
        $("monthSlider").value = state.t; refresh(false);
      }, 140);
    } else clearInterval(state.timer);
  }

  // ---------- case studies ----------
  function caseOffsets() {
    const byDistrict = {};
    CASES.forEach((c) => { (byDistrict[c.district] = byDistrict[c.district] || []).push(c); });
    const pos = {};
    Object.values(byDistrict).forEach((list) => {
      list.forEach((c, i) => {
        if (list.length === 1) { pos[c.id] = [c.lon, c.lat]; return; }
        const a = 2 * Math.PI * i / list.length - Math.PI / 2, r = 0.2;
        pos[c.id] = [c.lon + r * Math.cos(a), c.lat + r * Math.sin(a)];
      });
    });
    return pos;
  }
  function addCaseMarkers() {
    const pos = caseOffsets();
    CASES.forEach((c) => {
      const el = document.createElement("button");
      el.type = "button";
      el.className = "marker" + (c.type === "acute" ? " acute" : "");
      el.style.setProperty("--c", PATHWAY_COLS[c.pathway] || "#666");
      if (c.type !== "acute") el.style.background = PATHWAY_COLS[c.pathway] || "#666";
      el.setAttribute("aria-label", c.id + " " + c.name);
      el.title = c.id + " · " + c.name;
      const lab = document.createElement("span"); lab.className = "marker-label"; lab.textContent = c.id; el.appendChild(lab);
      el.addEventListener("click", (e) => { e.stopPropagation(); selectCase(c.id); });
      new maplibregl.Marker({ element: el }).setLngLat(pos[c.id]).addTo(map);
    });
  }
  function buildCaseGrid() {
    const grid = $("caseGrid");
    CASES.forEach((c) => {
      const b = document.createElement("button");
      b.type = "button"; b.className = "case-card"; b.style.setProperty("--c", PATHWAY_COLS[c.pathway] || "#666");
      const res = c.type === "acute"
        ? "Reported metric (" + metricName(c.metric) + "): " + fmt(c.before, 2) + " → " + fmt(c.during, 2) + " → " + fmt(c.after, 2) + " (before → event → after)"
        : "PM2.5 vs pre-war: " + fmtSigned(c.event_anom) + " µg/m³ in event period, " + (c.rest_anom === null ? "—" : fmtSigned(c.rest_anom) + " µg/m³") + " rest of war";
      b.innerHTML = '<div class="id">' + c.id + " · " + c.pathway + " · " + (c.type === "acute" ? "acute event" : "long-duration process") + "</div>" +
        '<div class="nm">' + c.name + "</div>" +
        '<div class="meta">' + c.district + " district · " + periodText(c) + "</div>" +
        '<div class="res">' + res + "</div>";
      b.addEventListener("click", () => { selectCase(c.id); document.getElementById("explorer").scrollIntoView({ behavior: "smooth" }); });
      grid.appendChild(b);
    });
  }
  function metricName(m) { return m === "Fire PM2.5" ? "fire-attributable PM2.5, µg/m³" : m === "Daily NO2" ? "HSTCM NO2, 10¹⁵ molec/cm²" : m; }
  function periodText(c) {
    const f = (s) => { const d = new Date(s + "T00:00:00Z"); return d.toLocaleDateString("en-GB", { day: c.type === "acute" ? "numeric" : undefined, month: "short", year: "numeric", timeZone: "UTC" }); };
    return c.start === c.end ? f(c.start) : f(c.start) + " – " + f(c.end);
  }

  function selectCase(id, noZoom) {
    const c = CASES.find((x) => x.id === id); if (!c) return;
    state.caseId = id;
    const ym = c.start.slice(0, 7), ti = D.months.indexOf(ym);
    if (ti >= 0 && state.mode === "month") { state.t = ti; $("monthSlider").value = ti; }
    selectDistrict(c.district, c, noZoom);
    refresh(false);
  }

  function selectDistrict(name, c, noZoom) {
    state.district = name;
    if (!c) state.caseId = null;
    map.setFilter("selected", ["==", ["get", "name"], name]);
    const i = D.index[name];
    const f = GEO.features.find((x) => x.properties.name === name);
    $("detailTitle").textContent = c ? c.id + " · " + c.name : name + " district";
    $("detailSub").textContent = c ? c.district + " district · " + c.pathway + " · " + (c.type === "acute" ? "acute event" : "long-duration process") + " · event period " + periodText(c)
                                   : (f ? f.properties.governorate + " governorate · " + Number(f.properties.area_sqkm).toLocaleString() + " km²" : "");
    // stats
    const anom = D.series.pm25_anomaly[i], months = D.months;
    let s = 0, n = 0; months.forEach((m, k) => { if (m >= "2011-03" && anom[k] !== null) { s += anom[k]; n += 1; } });
    const clim = D.prewar_clim[i].filter((v) => v !== null);
    const climMean = D.prewar_mean ? D.prewar_mean[i] : clim.reduce((a, b) => a + b, 0) / clim.length;   // as in Table S3a
    const warAnom = D.war_anom ? D.war_anom[i] : s / n;
    const stats = [["Pre-war PM2.5 mean", fmt(climMean) + " µg/m³"], ["War-period PM2.5 anomaly", fmtSigned(warAnom) + " µg/m³"]];
    if (c && c.type === "long") stats.push(["Event period", fmtSigned(c.event_anom) + " µg/m³"], ["Rest of war", c.rest_anom === null ? "— (whole war)" : fmtSigned(c.rest_anom) + " µg/m³"]);
    if (c && c.type === "acute") stats.push(["Before → event", fmt(c.before, 2) + " → " + fmt(c.during, 2)], ["Week after", fmt(c.after, 2)]);
    if (D.series.ucdp_events) { const ev = D.series.ucdp_events[i].reduce((a, b) => a + (b || 0), 0); stats.push(["UCDP events 2011–2024", ev.toLocaleString()]); }
    $("detailStats").innerHTML = stats.map(([k, v]) => '<div class="stat"><div class="k">' + k + '</div><div class="v">' + v + "</div></div>").join("");
    $("detailNote").textContent = c && c.type === "acute"
      ? "Daily chart: " + metricName(c.metric) + " (line, district mean) and active-fire detections (bars); grey = event day(s)."
      : "Monthly chart shows the selected measure for this district; shaded bands mark documented event periods of case studies in this district; the vertical line is the map month.";
    renderDistrictChart();
    renderAcuteChart(c && c.type === "acute" ? c : null);
    if (f && !noZoom) {
      const b = new maplibregl.LngLatBounds();
      const walk = (co) => { if (typeof co[0] === "number") b.extend(co); else co.forEach(walk); };
      walk(f.geometry.coordinates);
      map.fitBounds(b, { padding: 140, maxZoom: 7.6, duration: 600 });
    }
  }

  // ---------- charts ----------
  const bandPlugin = {
    id: "bands",
    beforeDatasetsDraw(chart, args, opts) {
      const { ctx, chartArea: a, scales: { x } } = chart; if (!opts || !opts.bands) return;
      ctx.save();
      opts.bands.forEach((b) => {
        const x0 = x.getPixelForValue(b.from - 0.5), x1 = x.getPixelForValue(b.to + 0.5);
        ctx.fillStyle = b.color || "rgba(120,120,120,.18)";
        ctx.fillRect(Math.max(x0, a.left), a.top, Math.min(x1, a.right) - Math.max(x0, a.left), a.bottom - a.top);
      });
      ctx.restore();
    },
    afterDatasetsDraw(chart, args, opts) {
      const { ctx, chartArea: a, scales: { x } } = chart;
      const cur = opts && typeof opts.cursor === "function" ? opts.cursor() : null;
      if (cur === null || cur === undefined) return;
      const xc = x.getPixelForValue(cur);
      if (xc < a.left || xc > a.right) return;
      ctx.save(); ctx.strokeStyle = css("--ink") || "#222"; ctx.setLineDash([3, 3]); ctx.lineWidth = 1.2;
      ctx.beginPath(); ctx.moveTo(xc, a.top); ctx.lineTo(xc, a.bottom); ctx.stroke(); ctx.restore();
    }
  };
  Chart.register(bandPlugin);
  function chartColors() { return { ink: css("--ink") || "#222", muted: css("--muted") || "#666", line: css("--line") || "#ddd" }; }

  function renderDistrictChart() {
    const name = state.district; if (!name) return;
    const i = D.index[name], key = state.mode === "phase" ? "pm25_anomaly" : state.varKey;
    const col = chartColors();
    const series = D.series[key][i];
    const datasets = [{ type: "line", label: D.vars[key].label, data: series, borderColor: "#b45309", backgroundColor: "#b45309",
                        borderWidth: 1.4, pointRadius: 0, spanGaps: false, yAxisID: "y" }];
    if (key === "pm25") datasets.push({ type: "line", label: "Pre-war mean, same calendar month", borderDash: [4, 3], borderColor: col.muted, borderWidth: 1, pointRadius: 0,
      data: D.months.map((m) => D.prewar_clim[i][+m.slice(5) - 1]), yAxisID: "y" });
    if (key === "pm25_anomaly") {
      const roll = series.map((_, k) => { let s = 0, n = 0; for (let j = k - 6; j <= k + 5; j++) { if (j >= 0 && j < series.length && series[j] !== null) { s += series[j]; n++; } } return n >= 9 ? s / n : null; });
      datasets.push({ type: "line", label: "12-month centred mean", data: roll, borderColor: col.ink, borderWidth: 2, pointRadius: 0, yAxisID: "y" });
    }
    const hasConf = !!D.series.ucdp_events && key !== "ucdp_events" && key !== "ucdp_deaths";
    if (hasConf) datasets.push({ type: "bar", label: "UCDP events (right axis)", data: D.series.ucdp_events[i], backgroundColor: "rgba(90,90,90,.35)", yAxisID: "y2", barPercentage: 1, categoryPercentage: 1 });
    const bands = CASES.filter((c) => c.district === name && c.type === "long").map((c) => ({
      from: D.months.indexOf(c.start.slice(0, 7)), to: D.months.indexOf(c.end.slice(0, 7)),
      color: hexA(PATHWAY_COLS[c.pathway], c.id === state.caseId ? 0.28 : 0.14) }));
    CASES.filter((c) => c.district === name && c.type === "acute").forEach((c) => { const k = D.months.indexOf(c.start.slice(0, 7)); bands.push({ from: k, to: k, color: hexA(PATHWAY_COLS[c.pathway], 0.5) }); });
    const cfg = {
      data: { labels: D.months, datasets },
      options: {
        responsive: true, maintainAspectRatio: false, animation: false, interaction: { mode: "index", intersect: false },
        plugins: { legend: { labels: { color: col.ink, boxWidth: 12, font: { size: 11 } } },
                   bands: { bands, cursor: () => (state.mode === "month" ? state.t : null) },
                   tooltip: { callbacks: { label: (ctx) => ctx.dataset.label + ": " + fmt(ctx.parsed.y, 2) } } },
        scales: {
          x: { ticks: { color: col.muted, maxRotation: 0, autoSkip: false, callback: (v, k) => (D.months[k].endsWith("-01") && +D.months[k].slice(0, 4) % 4 === 0 ? D.months[k].slice(0, 4) : "") }, grid: { display: false } },
          y: { ticks: { color: col.muted }, grid: { color: col.line }, title: { display: true, text: D.vars[key].label, color: col.muted, font: { size: 11 } } },
          y2: { display: hasConf, position: "right", ticks: { color: col.muted }, grid: { display: false }, beginAtZero: true }
        },
        onClick: (e, els, chart) => {
          const k = Math.round(chart.scales.x.getValueForPixel(e.x));
          if (k >= 0 && k < D.months.length && state.mode === "month") { state.t = k; $("monthSlider").value = k; refresh(false); }
        }
      }
    };
    if (tsChart) tsChart.destroy();
    tsChart = new Chart($("tsChart"), cfg);
  }

  function renderAcuteChart(c) {
    const box = $("acuteBox");
    if (!c || !ACUTE[c.id]) { box.hidden = true; if (acuteChart) { acuteChart.destroy(); acuteChart = null; } return; }
    box.hidden = false;
    const a = ACUTE[c.id], col = chartColors();
    const ev = a.period.map((p, k) => (p === "Event" ? k : null)).filter((k) => k !== null);
    const cfg = {
      data: { labels: a.dates.map((d) => d.slice(5)), datasets: [
        { type: "line", label: metricName(a.metric) + " (district mean)", data: a.value, borderColor: PATHWAY_COLS[c.pathway], backgroundColor: PATHWAY_COLS[c.pathway], borderWidth: 2, pointRadius: 2.5, yAxisID: "y" },
        { type: "bar", label: "Active-fire detections (right axis)", data: a.fire_count, backgroundColor: "rgba(213,94,0,.25)", yAxisID: "y2" }
      ] },
      options: {
        responsive: true, maintainAspectRatio: false, animation: false,
        plugins: { legend: { labels: { color: col.ink, boxWidth: 12, font: { size: 11 } } },
                   bands: { bands: ev.length ? [{ from: ev[0], to: ev[ev.length - 1] }] : [] },
                   title: { display: true, text: "Daily, 7 days before to 7 days after the event", color: col.muted, font: { size: 12, weight: "normal" } } },
        scales: { x: { ticks: { color: col.muted }, grid: { display: false } },
                  y: { ticks: { color: col.muted }, grid: { color: col.line } },
                  y2: { position: "right", beginAtZero: true, ticks: { color: col.muted }, grid: { display: false } } }
      }
    };
    if (acuteChart) acuteChart.destroy();
    acuteChart = new Chart($("acuteChart"), cfg);
  }
  function hexA(hex, a) {
    const h = (hex || "#777777").replace("#", ""); const n = parseInt(h, 16);
    return "rgba(" + ((n >> 16) & 255) + "," + ((n >> 8) & 255) + "," + (n & 255) + "," + a + ")";
  }
})();
