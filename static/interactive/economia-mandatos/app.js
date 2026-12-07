// Three formats of the same data, one panel per indicator:
// - "overlay": every term on the same 0-48 month clock. Hovering a panel
//   moves a cursor across every panel and the timeline.
// - "grid": one column per term, one row per indicator, shared y per row.
// - "calendar": the 12-month figures on real dates, with bands per president.
// The timeline doubles as the legend: hovering a row highlights a term and its
// checkbox shows or hides it in every format.

const { terms, presidents, indicators, events, periods, series, calendar } =
  window.MANDATOS;

const color = Object.fromEntries(presidents.map((p) => [p.president, p.color]));
const termColors = Object.fromEntries(terms.map((t) => [t.term, t.color]));
function termColor(term, president) {
  return president === "temer" ? color.temer : termColors[term];
}
const presidentLabel = Object.fromEntries(presidents.map((p) => [p.president, p.label]));
const termLabel = Object.fromEntries(terms.map((t) => [t.term, t.label]));
const termOrder = terms.map((t) => t.term);
// The last term in the table is the one in progress.
const currentTerm = termOrder.at(-1);

const state = {
  mode: "overlay",
  view: "stock",
  preset: "all",
  active: null,
  selected: new Set(termOrder),
};

// pt-BR formatting ---------------------------------------------------------

const locale = d3.formatLocale({
  decimal: ",",
  thousands: ".",
  grouping: [3],
  currency: ["R$ ", ""],
  minus: "−",
});
const fmtSigned = locale.format("+,.1f");
const fmtPlain = locale.format(",.1f");
const fmtTick = locale.format(",~f");
const fmtDate = (d) =>
  new Date(`${d}T12:00:00`).toLocaleDateString("pt-BR", { month: "short", year: "numeric" });
const fmtMonthLong = (d) =>
  new Date(`${d}T12:00:00`).toLocaleDateString("pt-BR", { month: "long", year: "numeric" });

// Changes carry a sign; levels (rates in the 12-month view) do not.
function formatValue(ind, v, view = state.view) {
  if (v == null) return "–";
  if (view === "stock") {
    return ind.type === "rate" ? `${fmtSigned(v)} p.p.` : `${fmtSigned(v)}%`;
  }
  return ind.type === "rate" ? `${fmtPlain(v)}%` : `${fmtSigned(v)}%`;
}

const monthTicks = [0, 12, 24, 36, 48];
const monthLabel = (m) => (m === 0 ? "Início" : `${m / 12} ano${m > 12 ? "s" : ""}`);
const monthsLabel = (m) => (m === 0 ? "início" : m === 1 ? "1 mês" : `${m} meses`);

// Lookups ------------------------------------------------------------------

// indicator -> term -> rows sorted by month (term clock)
const byIndicator = d3.group(series, (d) => d.indicator, (d) => d.term);

// indicator -> rows on real dates (calendar)
const toDate = (s) => new Date(`${s}T00:00:00Z`);
calendar.forEach((d) => (d.dt = toDate(d.date)));
const calByIndicator = d3.group(calendar, (d) => d.indicator);
const lastCalendarDate = d3.max(calendar, (d) => d.dt);
// Bands run to the first day after the period's last month.
const bands = periods.map((p) => ({
  ...p,
  x1: toDate(p.start),
  x2: d3.min([d3.utcMonth.offset(toDate(p.end), 1), d3.utcMonth.offset(lastCalendarDate, 1)]),
  label: p.term === "dilma2" ? (p.president === "temer" ? "Temer" : "Dilma II") : termLabel[p.term],
}));

// Value at month m; quarterly series fall back to the latest earlier quarter.
function valueAt(rows, m, maxLag = 0) {
  let hit = null;
  for (const r of rows) {
    if (r.month > m) break;
    if (r[state.view] != null && m - r.month <= maxLag) hit = r;
  }
  return hit;
}

// A line cannot communicate a term containing just one valid observation.
function isolatedObservations(rows, valueKey) {
  return [...d3.group(rows, row => row.term).values()].flatMap(group => {
    const valid = group.filter(row => row[valueKey] != null);
    return valid.length === 1 ? valid : [];
  });
}

// Split a term's rows at each change of president, repeating the boundary
// point so the line stays continuous while switching color.
function segments(rows) {
  const out = [];
  rows.forEach((r, i) => {
    out.push({ ...r, seg: r.president });
    const next = rows[i + 1];
    if (next && next.president !== r.president) out.push({ ...r, seg: next.president, president: next.president });
  });
  return out;
}

// Timeline -----------------------------------------------------------------

function renderTimeline() {
  const el = document.getElementById("timeline");
  const pct = (m) => `${(m / 48) * 100}%`;
  const lastMonth = d3.rollup(series, (v) => d3.max(v, (d) => d.month), (d) => d.term);
  // Month span of each president within each term, taken from the data.
  const spans = d3.rollup(
    series,
    (v) => d3.extent(v, (d) => d.month),
    (d) => d.term,
    (d) => d.president,
  );

  el.innerHTML = terms
    .map((t) => {
      // Each segment runs to the start of the next one, so a change of
      // president leaves no gap in the bar.
      const runs = [...(spans.get(t.term) ?? [])].sort((x, y) => x[1][0] - y[1][0]);
      const segs = runs
        .map(([p, [a, b]], i) => {
          const end = i < runs.length - 1 ? runs[i + 1][1][0] : t.term === currentTerm ? lastMonth.get(t.term) : b;
          return `<span class="tl-seg" style="left:${pct(a)};width:${pct(end - a)};background:${termColor(t.term, p)}" title="${presidentLabel[p]}"></span>`;
        })
        .join("");
      // Where labels collide they give way to numbers, explained below the axis.
      const evs = events
        .map((e, i) => ({ ...e, n: i + 1 }))
        .filter((e) => e.term === t.term)
        .map(
          (e) =>
            `<span class="tl-event" style="left:${pct(e.month)}" title="${e.label}"><b>${e.n}</b></span>` +
            `<span class="tl-event-label${e.month > 30 ? " left" : ""}" style="left:${pct(e.month)}">${e.label}</span>`,
        )
        .join("");
      return (
        `<div class="tl-row" data-term="${t.term}">` +
        `<label class="tl-label"><input type="checkbox" value="${t.term}" checked>${t.label}</label>` +
        `<div class="tl-track">${segs}${evs}</div></div>`
      );
    })
    .join("");

  el.insertAdjacentHTML(
    "beforeend",
    `<div class="tl-axis"><div></div><div>${monthTicks
      .map((m) => `<span style="left:${pct(m)}">${monthLabel(m)}</span>`)
      .join("")}</div></div><div class="tl-cursor"></div>` +
      `<p class="tl-notes">${events.map((e, i) => `<span><b>${i + 1}</b> ${e.short}</span>`).join(" · ")}</p>`,
  );

  fitTimeline();
  el.querySelectorAll(".tl-row").forEach((row) => {
    row.addEventListener("pointerenter", () => setActive(row.dataset.term));
    row.addEventListener("pointerleave", () => setActive(null));
  });
  el.addEventListener("change", (e) => {
    e.target.checked ? state.selected.add(e.target.value) : state.selected.delete(e.target.value);
    syncSelection();
  });
}

// Switch the timeline to numbered dots when any event label would overlap
// another label or spill out of its track.
function fitTimeline() {
  const el = document.getElementById("timeline");
  el.classList.remove("compact");
  const boxes = [...el.querySelectorAll(".tl-event-label")].map((node) => node.getBoundingClientRect());
  const track = el.querySelector(".tl-track").getBoundingClientRect();
  const clash = boxes.some((a, i) =>
    a.left < track.left || a.right > track.right ||
    boxes.slice(i + 1).some((b) =>
      Math.min(a.right, b.right) > Math.max(a.left, b.left) &&
      Math.min(a.bottom, b.bottom) > Math.max(a.top, b.top)));
  el.classList.toggle("compact", clash);
}

// Show every term (all = true) or none, then redraw.
function selectAll(all) {
  state.selected = new Set(all ? termOrder : []);
  document.querySelectorAll(".tl-label input").forEach((box) => (box.checked = all));
  syncSelection();
}

function syncSelection() {
  document.querySelectorAll(".tl-row").forEach((row) => {
    row.classList.toggle("off", !state.selected.has(row.dataset.term));
  });
  renderPanels();
}

// Panels -------------------------------------------------------------------

const panels = []; // overlay: { ind, groups, svg, x, y, cursor }; calendar: { ind, rows, svg, x, y, cursor }

const plotStyle = { background: "transparent", fontFamily: "Lato, sans-serif", fontSize: "11px" };
const gridColor = "#D3C6BA";
const ink = "#28292C";

function makeFigure(el, ind, unit) {
  const fig = document.createElement("figure");
  fig.className = "panel";
  const isFlow = state.mode === "calendar" || state.view === "flow";
  let title = ind.label;
  if (ind.id === "ipca") title = isFlow ? "Inflação em 12 meses" : "Inflação acumulada em cada mandato";
  if (ind.id === "pib") title = isFlow
    ? "PIB ante o mesmo trimestre do ano anterior"
    : "Crescimento do PIB em cada mandato";
  if (ind.id === "desemprego") title = isFlow
    ? "Taxa de desemprego"
    : "Variação do desemprego em cada mandato";
  if (ind.id === "renda") title = isFlow
    ? "Crescimento da renda real em 12 meses"
    : "Crescimento da renda real em cada mandato";
  if (ind.id === "juro_real") title = isFlow
    ? "Juro real em 12 meses"
    : "Variação do juro real em cada mandato";
  if (ind.id === "transacoes") title = isFlow
    ? "Saldo em transações correntes"
    : "Variação do saldo em transações correntes";
  if (ind.id === "cambio") title = isFlow
    ? "Variação do câmbio real em 12 meses"
    : "Variação do câmbio real em cada mandato";
  if (ind.id === "ibovespa") title = isFlow
    ? "Variação real do Ibovespa em 12 meses"
    : "Variação real do Ibovespa em cada mandato";
  if (ind.id === "imoveis") title = isFlow
    ? "Imóveis: valor real de garantia em 12 meses"
    : "Imóveis: valor real de garantia por mandato";
  fig.innerHTML = `<h2>${title}</h2><p class="unit">${unit}${ind.note ? ` · ${ind.note}` : ""}</p>`;
  el.appendChild(fig);
  return fig;
}

function finishPlot(fig, svg) {
  svg.querySelectorAll("[aria-label='y-grid'] line").forEach((l) => l.setAttribute("stroke", gridColor));
  fig.appendChild(svg);
  return d3.select(svg).append("g").attr("class", "cursor").style("pointer-events", "none");
}

function renderPanels() {
  const el = document.getElementById("panels");
  el.innerHTML = "";
  el.className = `panels mode-${state.mode}`;
  document.querySelector("main").dataset.mode = state.mode;
  panels.length = 0;
  setCursor(null);

  const shown = indicators.filter((ind) => state.preset === "all" || ind.long);
  if (state.mode === "grid") renderGrid(el, shown);
  else if (state.mode === "calendar") renderCalendar(el, shown);
  else renderOverlay(el, shown);
  applyActive();
}

// Overlay: all terms on the term clock.
function renderOverlay(el, shown) {
  for (const ind of shown) {
    const fig = makeFigure(el, ind, state.view === "stock" ? ind.unit_stock : ind.unit_flow);
    const all = byIndicator.get(ind.id) ?? new Map();
    const groups = new Map([...all].filter(([term]) => state.selected.has(term)));
    const isolated = isolatedObservations([...groups.values()].flat(), state.view);
    if (isolated.length) fig.insertAdjacentHTML("beforeend", `<p class="unit">${isolated.map(row => `${termLabel[row.term]}: somente ${fmtDate(row.date)}`).join("; ")}.</p>`);
    const marks = [...groups].flatMap(([t, rows]) => [
      Plot.line(segments(rows), {
        x: "month",
        y: state.view,
        z: "seg",
        stroke: (d) => termColor(d.term, d.president),
        strokeWidth: 1.6,
        className: `t-${t}`,
      }),
      Plot.dot(isolatedObservations(rows, state.view), {
        x: "month", y: state.view, r: 3.5,
        fill: row => termColor(row.term, row.president), className: `t-${t}`,
      }),
    ]);

    const svg = Plot.plot({
      width: fig.clientWidth,
      height: 210,
      marginLeft: 40,
      marginRight: overlayMarginRight,
      style: plotStyle,
      x: { domain: [0, 48], ticks: monthTicks, tickFormat: monthLabel, label: null },
      y: { grid: true, nice: true, tickFormat: fmtTick, label: null },
      marks: [Plot.ruleY([0], { stroke: "#898E93" }), ...marks],
    });
    const cursor = finishPlot(fig, svg);
    const panel = { ind, groups, svg, x: svg.scale("x"), y: svg.scale("y"), cursor };
    panels.push(panel);
    if (ind === shown[0]) labelLineEnds(panel);

    svg.addEventListener("pointermove", (event) => {
      const [px] = d3.pointer(event, svg);
      const m = Math.max(0, Math.min(48, Math.round(panel.x.invert(px))));
      setCursor(m, panel, event);
    });
    svg.addEventListener("pointerleave", () => setCursor(null));
  }
}

// Short names for the line ends; the 2015-18 track ends as Temer's.
const endLabel = (term, president) => (president === "temer" ? "Temer" : termLabel[term]);
// Room on the right of every overlay panel, so their x axes line up with the
// first panel, which carries the line-end labels.
const overlayMarginRight = 64;

// Label each line at its last observation, in a column right of the plot.
// Labels are pushed apart vertically so they never overlap.
function labelLineEnds(panel) {
  const gap = 12;
  const [bottom, top] = panel.y.range;
  const labels = [...panel.groups]
    .map(([term, rows]) => {
      const last = rows.filter((r) => r[state.view] != null).at(-1);
      return last && { term, president: last.president, y: panel.y.apply(last[state.view]) };
    })
    .filter(Boolean)
    .sort((a, b) => a.y - b.y);
  // Push down from the top, then back up from the bottom.
  labels.forEach((d, i) => (d.ly = Math.max(d.y, i ? labels[i - 1].ly + gap : top)));
  for (let i = labels.length - 1; i >= 0; i--) {
    const limit = i < labels.length - 1 ? labels[i + 1].ly - gap : bottom;
    labels[i].ly = Math.min(labels[i].ly, limit);
  }
  const x = panel.x.apply(48) + 6;
  const svg = d3.select(panel.svg);
  labels.forEach((d) => {
    svg
      .append("g")
      .attr("class", `t-${d.term}`)
      .append("text")
      .attr("x", x)
      .attr("y", d.ly)
      .attr("dy", "0.32em")
      .attr("text-anchor", "start")
      .attr("font-size", 10)
      .attr("font-weight", 700)
      .attr("fill", termColor(d.term, d.president))
      .text(endLabel(d.term, d.president));
  });
}

// Grid: one facet per selected term, with local headers and time ticks. The
// layout follows the width of the panel, not the viewport, so it also holds
// inside an iframe. When every term fits a column of at least `gridColumn`
// pixels, the facets sit in one row; otherwise they wrap into balanced rows.
const gridColumn = 110;

function gridLayout(width, nTerms) {
  const wideWidth = width - 40 - 32;
  if (wideWidth / Math.max(nTerms, 1) >= gridColumn) return { wrapped: false, plotWidth: wideWidth };
  const plotWidth = width - 40 - 16;
  return { wrapped: true, plotWidth, maxPerRow: Math.max(2, Math.floor(plotWidth / gridColumn)) };
}

function renderGrid(el, shown) {
  const selected = termOrder.filter((t) => state.selected.has(t));
  const layout = gridLayout(el.clientWidth, selected.length);
  const wrapped = layout.wrapped;
  const facetHeight = wrapped ? 104 : 150;

  shown.forEach((ind) => {
    const fig = makeFigure(el, ind, state.view === "stock" ? ind.unit_stock : ind.unit_flow);
    const all = byIndicator.get(ind.id) ?? new Map();
    const missing = selected.filter(t => !(all.get(t) || []).some(row => row[state.view] != null))
      .map(term => ({ term, label: ind.id === "pib" && term === "fhc1" && state.view === "stock"
        ? "Sem base em\ndez. de 1994"
        : ind.id === "divida" && term === "lula1" && state.view === "stock"
          ? "Sem base em\ndez. de 2002" : "Sem dados\nnesta visão" }));
    // A single row keeps a column per term, so columns line up across panels.
    // Wrapped rows drop the empty facets and say once which terms they omit.
    const cols = wrapped ? selected.filter((t) => !missing.some((m) => m.term === t)) : selected;
    if (wrapped && missing.length) {
      const notes = d3.groups(missing, (m) => m.label.replace("\n", " "))
        .map(([label, ms]) => `${label}: ${listPt(ms.map((m) => termLabel[m.term]))}.`);
      fig.insertAdjacentHTML("beforeend", `<p class="unit">${notes.join(" ")}</p>`);
    }
    // Rows are balanced: eight terms at up to five per row become 4 + 4.
    const nRows = wrapped ? Math.max(1, Math.ceil(cols.length / layout.maxPerRow)) : 1;
    const perRow = wrapped ? Math.max(1, Math.ceil(cols.length / nRows)) : Math.max(cols.length, 1);
    // Below the minimum column width the middle tick gives way.
    const xTicks = layout.plotWidth / perRow >= gridColumn ? [0, 24, 48] : [0, 48];
    const slot = (term) => cols.indexOf(term);
    const fx = (d) => (wrapped ? slot(d.term) % perRow : d.term);
    const fy = wrapped ? (d) => Math.floor(slot(d.term) / perRow) : undefined;
    const data = cols.flatMap((t) => (all.has(t) ? segments(all.get(t)) : []));
    const isolated = isolatedObservations(cols.flatMap(t => all.get(t) || []), state.view);
    const singleLabels = isolated.map(row => ({ term: row.term, label: `Somente\n${fmtDate(row.date)}` }));
    const values = data.map(row => row[state.view]).filter(value => value != null);
    const labelY = values.length ? d3.mean(d3.extent(values)) : 0;
    const facet = { fx, fy };
    // Wrapped facets are named inside the plot; a single row by the top facet
    // axis.
    const headers = wrapped
      ? [Plot.text(cols.map((term) => ({ term })), {
          ...facet, text: (d) => termLabel[d.term], frameAnchor: "top-left",
          dy: -14, fontWeight: 700, fill: "#505358", fontSize: 10.5,
        })]
      : [];
    const svg = Plot.plot({
      width: fig.clientWidth,
      height: (wrapped ? 20 : 24) + 24 + nRows * facetHeight,
      marginLeft: 40,
      marginRight: wrapped ? 16 : 32,
      marginTop: wrapped ? 20 : 24,
      marginBottom: 24,
      style: plotStyle,
      fx: wrapped
        ? { domain: d3.range(perRow), axis: null, padding: 0.32 }
        : { domain: cols, tickFormat: (t) => termLabel[t], axis: "top", label: null, padding: 0.35 },
      fy: wrapped ? { domain: d3.range(nRows), axis: null, padding: 0.3 } : undefined,
      x: { domain: [0, 48], ticks: xTicks, tickFormat: monthLabel, label: null },
      y: { grid: true, nice: true, ticks: 3, tickFormat: fmtTick, label: null },
      marks: [
        Plot.ruleX([12, 24, 36], { stroke: gridColor, strokeOpacity: 0.6 }),
        Plot.ruleY([0], { stroke: "#898E93" }),
        ...headers,
        Plot.text([...(wrapped ? [] : missing), ...singleLabels], { ...facet, x: 24, y: labelY, text: "label", fill: "#505358", fontSize: 10 }),
        Plot.dot(isolated, { ...facet, x: "month", y: state.view, r: 3.5, fill: row => termColor(row.term, row.president) }),
        Plot.line(data, {
          ...facet,
          x: "month",
          y: state.view,
          z: "seg",
          stroke: (d) => termColor(d.term, d.president),
          strokeWidth: 1.4,
        }),
        Plot.tip(
          data,
          Plot.pointerX({
            ...facet,
            x: "month",
            y: state.view,
            title: (d) => `${termLabel[d.term]} · ${fmtDate(d.date)}\n${formatValue(ind, d[state.view])}`,
            // Above the point, clear of the line it describes.
            anchor: "bottom",
            dy: -10,
          }),
        ),
      ],
    });
    finishPlot(fig, svg);
  });
}

// Calendar: 12-month figures on real dates, bands per president. The x
// domain shrinks to the span of the selected terms.
function renderCalendar(el, shown) {
  const sel = bands.filter((b) => state.selected.has(b.term));
  const domain = sel.length
    ? [d3.min(sel, (b) => b.x1), d3.max(sel, (b) => b.x2)]
    : [d3.min(bands, (b) => b.x1), d3.max(bands, (b) => b.x2)];
  // Selected terms get a stronger band. Two marks with constant opacity,
  // because an opacity channel would be rescaled by Plot's opacity scale.
  const bandRect = (data, fillOpacity) =>
    Plot.rect(data, { x1: "x1", x2: "x2", fill: (d) => termColor(d.term, d.president), fillOpacity });
  const bandMarks = [
    bandRect(sel, 0.14),
    bandRect(bands.filter((b) => !state.selected.has(b.term)), 0.03),
    Plot.ruleX(bands, { x: "x1", stroke: "#FFF1E5", strokeWidth: 1 }),
  ];
  const xOpts = { type: "utc", domain, label: null };

  // Header strip naming each band, placed under the first panel's title so it
  // reads as part of the plot below it.
  const head = document.createElement("div");
  head.className = "cal-head";
  el.appendChild(head);
  head.appendChild(
    Plot.plot({
      width: el.clientWidth,
      height: 26,
      marginLeft: 40,
      marginRight: 32,
      marginTop: 0,
      marginBottom: 0,
      style: plotStyle,
      x: { ...xOpts, axis: null },
      y: { axis: null },
      marks: [
        ...bandMarks,
        Plot.text(bands, {
          x: (d) => new Date((+d.x1 + +d.x2) / 2),
          text: "label",
          fill: ink,
          fontWeight: 700,
          clip: true,
        }),
      ],
    }),
  );

  // Band labels that do not fit their band are dropped and listed in a key
  // below the strip. When at most one label would remain, the strip keeps
  // only its colors and the key lists every selected band.
  const header = head.querySelector("svg");
  const headerScale = header.scale("x");
  const nodes = [...header.querySelectorAll("text")].map((node) => ({
    node,
    band: bands.find((band) => band.label === node.textContent),
  }));
  const fits = ({ node, band }) => {
    const left = Math.max(40, headerScale.apply(band.x1));
    const right = Math.min(el.clientWidth - 32, headerScale.apply(band.x2));
    return node.getComputedTextLength() + 8 <= right - left;
  };
  const shownLabels = nodes.filter((d) => d.band && state.selected.has(d.band.term) && fits(d));
  const keepLabels = shownLabels.length > 1 ? new Set(shownLabels) : new Set();
  nodes.forEach((d) => {
    if (!keepLabels.has(d)) d.node.remove();
  });
  const keyed = sel.filter((band) => ![...keepLabels].some((d) => d.band === band));
  if (keyed.length) {
    const key = document.createElement("div");
    key.className = "cal-key";
    key.innerHTML = keyed
      .map((band) => `<span><i style="background:${termColor(band.term, band.president)}"></i>${band.label}</span>`)
      .join("");
    // Above the strip, so the strip stays flush with the plot below it.
    head.prepend(key);
  }

  for (const ind of shown) {
    const fig = makeFigure(el, ind, ind.unit_flow);
    if (ind === shown[0]) fig.appendChild(head);
    const available = calByIndicator.get(ind.id) ?? [];
    const rows = available.filter(row => state.selected.has(row.term));
    if (!rows.length) {
      const start = d3.min(available, row => row.date);
      const message = !state.selected.size ? "Selecione um mandato."
        : `Sem dados para os mandatos selecionados${start ? `; série disponível desde ${fmtDate(start)}` : ""}.`;
      fig.insertAdjacentHTML("beforeend", `<p class="unit" role="status">${message}</p>`);
      continue;
    }
    const isolated = isolatedObservations(rows, "value");
    const lineRows = continuousRuns(rows, ind.id === "pib" ? 3 : 1);
    if (isolated.length) fig.insertAdjacentHTML("beforeend", `<p class="unit">${isolated.map(row => `${termLabel[row.term]}: somente ${fmtDate(row.date)}`).join("; ")}.</p>`);
    const svg = Plot.plot({
      width: fig.clientWidth,
      height: 170,
      marginLeft: 40,
      marginRight: 32,
      marginTop: 10,
      style: plotStyle,
      x: xOpts,
      y: { grid: true, nice: true, ticks: 4, tickFormat: fmtTick, label: null },
      marks: [
        ...bandMarks,
        Plot.ruleY([0], { stroke: "#898E93" }),
        Plot.line(lineRows, { x: "dt", y: "value", z: "run", stroke: "#28292C", strokeWidth: 1.3, clip: true }),
        Plot.dot(isolated, { x: "dt", y: "value", r: 3.5, fill: "#28292C", clip: true }),
      ],
    });
    const cursor = finishPlot(fig, svg);
    const byDate = new Map(rows.map((r) => [r.date, r]));
    const panel = { ind, byDate, svg, x: svg.scale("x"), y: svg.scale("y"), cursor };
    panels.push(panel);

    svg.addEventListener("pointermove", (event) => {
      const [px] = d3.pointer(event, svg);
      setCursor(d3.utcMonth.floor(panel.x.invert(px)), panel, event);
    });
    svg.addEventListener("pointerleave", () => setCursor(null));
  }
}

// Number each stretch of consecutive observations, so a calendar line runs
// across term boundaries but breaks where unselected terms leave a gap.
function continuousRuns(rows, step) {
  let run = 0;
  return rows.map((row, i) => {
    if (i && d3.utcMonth.count(rows[i - 1].dt, row.dt) > step) run += 1;
    return { ...row, run };
  });
}

// Linked cursor ------------------------------------------------------------

// `at` is a month on the term clock (overlay) or a Date (calendar).
function setCursor(at, source, event) {
  const tl = document.querySelector(".tl-cursor");
  const tooltip = document.getElementById("tooltip");
  panels.forEach((p) => p.cursor.selectAll("*").remove());
  if (at == null) {
    if (tl) tl.style.display = "none";
    tooltip.style.display = "none";
    return;
  }
  if (state.mode === "calendar") return calendarCursor(at, source, event);

  // Timeline cursor sits over the track column, right of the labels.
  tl.style.display = "block";
  tl.style.left = `calc(var(--tl-label) + (100% - var(--tl-label)) * ${at / 48})`;

  for (const p of panels) {
    const points = [...p.groups]
      .map(([term, rows]) => ({ term, row: valueAt(rows, at, p.ind.id === "pib" ? 2 : 0) }))
      .filter((d) => d.row);
    drawRule(p, p.x.apply(at));
    p.cursor
      .selectAll("circle")
      .data(points.filter((d) => !state.active || d.term === state.active))
      .join("circle")
      .attr("cx", (d) => p.x.apply(d.row.month))
      .attr("cy", (d) => p.y.apply(d.row[state.view]))
      .attr("r", 3.5)
      .attr("fill", (d) => termColor(d.term, d.row.president))
      .attr("stroke", "#FFF1E5");

    if (p === source) {
      const rows = points
        .sort((a, b) => b.row[state.view] - a.row[state.view])
        .map(({ term, row }) =>
          tooltipRow(row, termLabel[term], fmtDate(row.date), formatValue(p.ind, row[state.view]), term === state.active),
        );
      showTooltip(`${p.ind.label} · ${monthsLabel(at)}`, rows, event);
    }
  }
}

// Quarterly series fall back to the latest quarter within two months.
function calendarValue(p, dt) {
  if (!bands.some((band) => state.selected.has(band.term) && dt >= band.x1 && dt < band.x2)) return null;
  const maxLag = p.ind.id === "pib" ? 2 : 0;
  for (let k = 0; k <= maxLag; k++) {
    const key = d3.utcMonth.offset(dt, -k).toISOString().slice(0, 10);
    if (p.byDate.has(key)) return p.byDate.get(key);
  }
  return null;
}

function calendarCursor(dt, source, event) {
  document.getElementById("tooltip").style.display = "none";
  for (const p of panels) {
    drawRule(p, p.x.apply(dt));
    const row = calendarValue(p, dt);
    if (!row) continue;
    p.cursor
      .append("circle")
      .attr("cx", p.x.apply(row.dt))
      .attr("cy", p.y.apply(row.value))
      .attr("r", 3.5)
      .attr("fill", termColor(row.term, row.president))
      .attr("stroke", "#FFF1E5");
    if (p === source) {
      const who = row.term === "dilma2" ? presidentLabel[row.president] : termLabel[row.term];
      showTooltip(p.ind.label, [tooltipRow(row, who, fmtDate(row.date), formatValue(p.ind, row.value, "flow"))], event);
    }
  }
}

function drawRule(p, cx) {
  const [y0, y1] = p.y.range;
  p.cursor.append("line").attr("x1", cx).attr("x2", cx).attr("y1", y0).attr("y2", y1).attr("stroke", "#28292C").attr("stroke-width", 0.8);
}

function tooltipRow(row, label, when, value, active = false) {
  return (
    `<div class="row${active ? " active" : ""}"><span class="sw" style="background:${termColor(row.term, row.president)}"></span>` +
    `<span>${label}<span class="when">${when}</span></span><span class="val">${value}</span></div>`
  );
}

function showTooltip(head, rows, event) {
  const tooltip = document.getElementById("tooltip");
  tooltip.innerHTML = `<div class="head">${head}</div>${rows.join("") || "Sem dados"}`;
  tooltip.style.display = "block";
  tooltip.style.left = "0px";
  tooltip.style.top = "0px";
  const { width, height } = tooltip.getBoundingClientRect();
  const padding = 8;
  const left = event.clientX + 16 + width <= window.innerWidth - padding
    ? event.clientX + 16
    : event.clientX - width - 16;
  const top = event.clientY + 12 + height <= window.innerHeight - padding
    ? event.clientY + 12
    : event.clientY - height - 12;
  tooltip.style.left = `${Math.max(padding, Math.min(left, window.innerWidth - width - padding))}px`;
  tooltip.style.top = `${Math.max(padding, Math.min(top, window.innerHeight - height - padding))}px`;
}

function setActive(term) {
  state.active = term;
  applyActive();
}

function applyActive() {
  document.querySelector("main").classList.toggle("dim", !!state.active);
  document.querySelectorAll("[data-term], g[class^='t-']").forEach((node) => {
    const term = node.dataset?.term ?? node.getAttribute("class").replace("t-", "");
    node.classList.toggle("active", term === state.active);
  });
}

// Wiring -------------------------------------------------------------------

document.querySelector(".controls").addEventListener("change", (e) => {
  state[e.target.name] = e.target.value;
  renderPanels();
});
document.getElementById("select-all").addEventListener("click", () => selectAll(true));
document.getElementById("select-none").addEventListener("click", () => selectAll(false));

let resizeTimer;
window.addEventListener("resize", () => {
  clearTimeout(resizeTimer);
  resizeTimer = setTimeout(() => {
    fitTimeline();
    renderPanels();
  }, 150);
});

// Data end: the latest month across series, naming the series that stop
// earlier.
const seriesEnd = d3.rollup(series, (v) => d3.max(v, (d) => d.date), (d) => d.indicator);
const dataEnd = d3.max(seriesEnd.values());
const lagging = d3.groups(
  indicators.filter((ind) => seriesEnd.get(ind.id) < dataEnd),
  (ind) => seriesEnd.get(ind.id),
);
const laggingText = lagging
  .map(([end, inds]) => `${listPt(inds.map((ind) => lowerFirst(ind.label)))} até ${fmtMonthLong(end)}`)
  .join("; ");

// Lowercase an indicator name inside a sentence, keeping acronyms (PIB).
function lowerFirst(label) {
  return /^[A-Z]{2}/.test(label) ? label : label[0].toLowerCase() + label.slice(1);
}

function listPt(items) {
  return items.length < 2 ? items.join("") : `${items.slice(0, -1).join(", ")} e ${items.at(-1)}`;
}

document.getElementById("data-end").textContent = `, de ${fmtMonthLong(dataEnd)}`;
document.getElementById("footer").innerHTML =
  "Fontes: IBGE, BCB e B3 (via Ipeadata). " +
  `Valores reais; Ibovespa e imóveis deflacionados pelo IPCA. ` +
  `Dados até ${fmtMonthLong(dataEnd)}${laggingText ? ` (${laggingText})` : ""}. Elaboração: EKIO.`;

renderTimeline();
renderPanels();
// Web fonts change label widths, so measure the timeline again once they load.
document.fonts?.ready.then(fitTimeline);
