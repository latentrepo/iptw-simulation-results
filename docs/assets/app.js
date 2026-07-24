// Static results explorer. Reads precomputed summaries from data/summaries.json
// and swaps prerendered plot images. Table formatting mirrors the R app.

// build stamp, replaced at build time so plain refreshes pick up new deploys
const BUILD = "20260724135552";

let PERF = [];
let BALANCE = [];

const $ = (id) => document.getElementById(id);

const prettyDgm = (x) => ({ nb_bin: "NegBin", pois_bin: "Poisson" }[x] || x);

const keyStr = (x) => String(x).replace(".", "p");

// Method order used in the manuscript
const METHOD_ORDER = ["Unadjusted", "Adjusted", "Multinomial", "CBPS", "npCBPS", "GBM", "Energy"];
const methodRank = (m) => {
  const i = METHOD_ORDER.indexOf(m);
  return i === -1 ? METHOD_ORDER.length : i;
};

function scenarioKey() {
  return [
    keyStr($("sel-ate").value),
    mechValue(),
    keyStr(phiValue()),
    $("sel-weight").value
  ].join("_");
}

function mechValue() {
  return Number($("sel-ate").value) === 1.1 ? $("sel-mech").value : "complete";
}

function phiValue() {
  if (Number($("sel-ate").value) !== 1.1) return 0;
  return mechValue() === "complete" ? 0 : Number($("sel-phi").value);
}

function checkedValues(boxId) {
  return [...document.querySelectorAll(`#${boxId} input:checked`)].map(el => el.value);
}

// Formatting helpers, kept in line with the R app -----------------------------

const f3 = (x) => (x === null || !isFinite(x)) ? "" : x.toFixed(3);

function fmtPair(est, mcse) {
  return `${f3(est)} (${f3(mcse)})`;
}

function fmtRelBias(est, mcse) {
  if (est === null || mcse === null || !isFinite(est) || !isFinite(mcse)) return "–";
  return `${(est * 100).toFixed(1)}% (${(mcse * 100).toFixed(1)}%)`;
}

function fmtBalanceNum(x, isEss) {
  if (x === null || !isFinite(x)) return "";
  const ax = Math.abs(x);
  if (ax < 1e-4 && x !== 0) return "<0.0001";
  if (ax < 1e-3 && ax >= 1e-4) return "<0.001";
  if (isEss) return Math.round(x).toLocaleString("en-GB");
  return x.toFixed(3);
}

// Table rendering --------------------------------------------------------------

function currentRows(data) {
  const ate = Number($("sel-ate").value);
  const mech = mechValue();
  const phi = phiValue();
  const weight = $("sel-weight").value;
  const dgms = checkedValues("chk-dgm");
  const methods = checkedValues("chk-method");
  return data.filter(r =>
    Number(r.ate_exp) === ate && r.mech === mech &&
    Number(r.phi) === phi && r.weight === weight &&
    dgms.includes(r.dgm) && methods.includes(r.method)
  );
}

const PERF_NOTE = "Entries are Monte Carlo summaries over 2,000 simulated " +
  "datasets. Point estimates and confidence intervals were derived from " +
  "weighted Poisson regression models with a sandwich estimator for variance. " +
  "Unweighted outcome regressions (adjusted and unadjusted) are shown for " +
  "comparison. All IPTW methods used stabilised weights. (np)CBPS &ndash; " +
  "(Non-Parametric) Covariate Balancing Propensity Scores; Emp. SE &ndash; " +
  "Empirical Standard Error; GBM &ndash; Generalised Boosted Models; MCSE " +
  "&ndash; Monte Carlo Standard Error; Model SE &ndash; Model-Based Standard " +
  "Error; Rel. Bias &ndash; Relative Bias.";

const BAL_NOTE = "The &epsilon;<sub>C</sub> metric and the absolute " +
  "treatment&ndash;covariate correlations were averaged across the three " +
  "confounders. (np)CBPS &ndash; (Non-Parametric) Covariate Balancing " +
  "Propensity Scores; Dw &ndash; distance metric optimised by the " +
  "energy-balancing approach; &epsilon;<sub>A</sub> &ndash; energy distance " +
  "between the weighted and unweighted marginal distributions of the " +
  "exposure; &epsilon;<sub>C</sub> &ndash; energy distance between the " +
  "weighted and unweighted marginal distributions of the covariates; ESS " +
  "&ndash; Effective Sample Size; GBM &ndash; Generalised Boosted Models; " +
  "&rho;<sub>w</sub> &ndash; average weighted treatment&ndash;covariate " +
  "correlation; perc &ndash; percentile; SD &ndash; standard deviation.";

function perfHeaders() {
  const dagger = Number($("sel-ate").value) === 1.0 ? "<sup>†</sup>" : "";
  return ["Exposure", "Method", "Bias (MCSE)", `Rel. Bias (MCSE)${dagger}`,
          "Emp. SE", "Model SE", "Coverage (MCSE)"];
}

const BAL_HEADERS = ["Exposure", "Method", "Mean ESS", "SD ESS",
  "5<sup>th</sup> perc ESS", "95<sup>th</sup> perc ESS",
  "Mean D<sub>w</sub>", "SD D<sub>w</sub>",
  "Mean &epsilon;<sub>A</sub>", "Mean &epsilon;<sub>C</sub>",
  "Mean |&rho;<sub>w</sub>|", "SD |&rho;<sub>w</sub>|",
  "95<sup>th</sup> |&rho;<sub>w</sub>|", "Max |&rho;<sub>w</sub>|"];

function perfCells(r) {
  return [prettyDgm(r.dgm), r.method,
    fmtPair(r.bias_est, r.bias_mcse),
    fmtRelBias(r.rbias_est, r.rbias_mcse),
    f3(r.empse_est), f3(r.modelse_est),
    fmtPair(r.cover_est, r.cover_mcse)];
}

function balanceCells(r) {
  return [prettyDgm(r.dgm), r.method,
    fmtBalanceNum(r.Mean_ESS, true), fmtBalanceNum(r.SD_ESS, true),
    fmtBalanceNum(r.P5_ESS, true), fmtBalanceNum(r.P95_ESS, true),
    fmtBalanceNum(r.Dw_mean), fmtBalanceNum(r.Dw_sd),
    fmtBalanceNum(r.eps_A_mean), fmtBalanceNum(r.eps_C_mean),
    fmtBalanceNum(r.Mean_rho), fmtBalanceNum(r.SD_rho),
    fmtBalanceNum(r.P95_rho), fmtBalanceNum(r.Max_rho)];
}

let sortState = { col: null, dir: 1 };

// keep the note aligned with the table width, skip while the pane is hidden
function syncNoteWidth() {
  const tableEl = document.querySelector("#tablebox table");
  if (!tableEl) return;
  const w = Math.min(tableEl.offsetWidth, $("tablebox").clientWidth);
  if (w > 0) $("tablenote").style.width = w + "px";
}

function cellSortValue(text) {
  const t = text.trim();
  if (t === "" || t === "–") return null;
  const m = t.match(/^<?\s*(-?\d+(?:\.\d+)?)/);
  if (m) return parseFloat(m[1]) * (t.startsWith("<") ? 0.999 : 1);
  const n = parseFloat(t.replace(/,/g, ""));
  return isFinite(n) ? n : null;
}

function sortRows(rows) {
  return rows.slice().sort((a, b) =>
    prettyDgm(a.dgm).localeCompare(prettyDgm(b.dgm)) ||
    methodRank(a.method) - methodRank(b.method));
}

function applyColumnSort(rows, cellsOf, absCols) {
  if (sortState.col === null) return rows;
  const idx = sortState.col;
  const dir = sortState.dir;
  const useAbs = absCols.includes(idx);
  return rows.slice().sort((a, b) => {
    const ca = cellsOf(a)[idx];
    const cb = cellsOf(b)[idx];
    let na = cellSortValue(ca);
    let nb = cellSortValue(cb);
    if (useAbs) {
      if (na !== null) na = Math.abs(na);
      if (nb !== null) nb = Math.abs(nb);
    }
    if (na !== null && nb !== null) return (na - nb) * dir;
    if (na === null && nb === null) return String(ca).localeCompare(String(cb)) * dir;
    return na === null ? 1 : -1;
  });
}

function renderTable() {
  const isModels = $("sel-view").value === "models";
  let rows = sortRows(currentRows(isModels ? PERF : BALANCE));
  const headers = isModels ? perfHeaders() : BAL_HEADERS;
  const cellsOf = isModels ? perfCells : balanceCells;
  // bias and relative bias sort on magnitude
  const absCols = isModels ? [2, 3] : [];
  rows = applyColumnSort(rows, cellsOf, absCols);

  let html = "<table class='results'><thead><tr>";
  html += headers.map((h, i) => {
    let mark = "<span class='sort-ind'>&#8645;</span>";
    if (sortState.col === i) {
      mark = sortState.dir === 1
        ? "<span class='sort-ind active'>&#9650;</span>"
        : "<span class='sort-ind active'>&#9660;</span>";
    }
    return `<th class="sortable" data-col="${i}">${h}${mark}</th>`;
  }).join("");
  html += "</tr></thead><tbody>";
  if (!rows.length) {
    html += `<tr><td colspan='${headers.length}'>No data for this combination.</td></tr>`;
  } else {
    for (const r of rows) {
      html += "<tr>" + cellsOf(r).map(c => `<td>${c}</td>`).join("") + "</tr>";
    }
  }
  html += "</tbody></table>";
  $("tablebox").innerHTML = html;
  document.querySelectorAll("#tablebox th.sortable").forEach(th =>
    th.addEventListener("click", () => {
      const col = Number(th.dataset.col);
      if (sortState.col === col) {
        sortState.dir = -sortState.dir;
      } else {
        sortState = { col: col, dir: 1 };
      }
      renderTable();
    }));

  let note = isModels ? PERF_NOTE : BAL_NOTE;
  if (isModels && Number($("sel-ate").value) === 1.0) {
    note += " † Relative bias is undefined when the true value is zero " +
            "(RR = 1.0), so cells show a dash.";
  }
  $("tablenote").innerHTML = note;

  syncNoteWidth();
}

// Plots -----------------------------------------------------------------------

function dgmVariant() {
  const dgms = checkedValues("chk-dgm");
  if (dgms.length === 2) return "both";
  if (dgms.length === 1) return dgms[0] === "nb_bin" ? "nb" : "pois";
  return null;
}

function renderPlots() {
  const key = scenarioKey();
  const v = dgmVariant();
  for (const [img, pre, ext] of [["img-bias", "bias", "svg"],
                                 ["img-coverage", "cov", "svg"],
                                 ["img-zip", "zip", "png"]]) {
    const el = $(img);
    if (!v) {
      el.removeAttribute("src");
      el.alt = "Select at least one exposure distribution.";
    } else {
      el.src = `plots/${pre}_${key}_${v}.${ext}?v=${BUILD}`;
    }
  }
}

// Controls --------------------------------------------------------------------

function fillSelect(id, values, labels) {
  const sel = $(id);
  sel.innerHTML = "";
  values.forEach((v, i) => {
    const o = document.createElement("option");
    o.value = v;
    o.textContent = labels ? labels[i] : v;
    sel.appendChild(o);
  });
}

function fillChecks(id, values, labels, checked) {
  const box = $(id);
  box.innerHTML = "";
  values.forEach((v, i) => {
    const lab = document.createElement("label");
    const inp = document.createElement("input");
    inp.type = "checkbox";
    inp.value = v;
    inp.checked = checked.includes(v);
    inp.addEventListener("change", update);
    lab.appendChild(inp);
    lab.appendChild(document.createTextNode(labels ? labels[i] : v));
    box.appendChild(lab);
  });
}

function refreshConditionalControls() {
  const isMain = Number($("sel-ate").value) === 1.1;
  $("wrap-mech").style.display = isMain ? "" : "none";
  $("wrap-phi").style.display = isMain && $("sel-mech").value !== "complete" ? "" : "none";

  if (isMain) {
    const phis = [...new Set(
      PERF.filter(r => r.mech === $("sel-mech").value).map(r => Number(r.phi))
    )].filter(p => p > 0).sort();
    const cur = $("sel-phi").value;
    fillSelect("sel-phi", phis);
    if (phis.map(String).includes(cur)) $("sel-phi").value = cur;
  }
}

function refreshMethodChecks() {
  const isModels = $("sel-view").value === "models";
  let methods = [...new Set(PERF.map(r => r.method))];
  if (!isModels) methods = methods.filter(m => !["Unadjusted", "Adjusted"].includes(m));
  methods.sort((a, b) => methodRank(a) - methodRank(b));
  sortState = { col: null, dir: 1 };
  fillChecks("chk-method", methods, null, methods);
}

function update() {
  refreshConditionalControls();
  renderTable();
  renderPlots();
  const isModels = $("sel-view").value === "models";
  for (const t of ["bias", "coverage", "zip"]) {
    document.querySelector(`[data-tab='${t}']`).style.display = isModels ? "" : "none";
  }
  if (!isModels) activateTab("table");
}

function activateTab(name) {
  document.querySelectorAll(".tab").forEach(el =>
    el.classList.toggle("active", el.dataset.tab === name));
  document.querySelectorAll(".pane").forEach(el =>
    el.classList.toggle("active", el.id === `pane-${name}`));
  if (name === "table") syncNoteWidth();
}

function downloadPlot() {
  const active = document.querySelector(".pane.active img");
  if (!active || !active.src) {
    alert("Open a plot tab first, then download.");
    return;
  }
  const a = document.createElement("a");
  a.href = active.src;
  a.download = active.src.split("/").pop().split("?")[0];
  a.click();
}

function downloadCsv() {
  const box = $("tablebox");
  const rows = [...box.querySelectorAll("tr")].map(tr =>
    [...tr.children].map(td => td.textContent).join(","));
  const blob = new Blob([rows.join("\r\n")], { type: "text/csv;charset=utf-8;" });
  const a = document.createElement("a");
  a.href = URL.createObjectURL(blob);
  a.download = `summary-${new Date().toISOString().slice(0, 10)}.csv`;
  a.click();
  URL.revokeObjectURL(a.href);
}

// Init ------------------------------------------------------------------------

// reload once if a newer build is live, so plain refreshes always update
fetch("build.txt", { cache: "no-store" })
  .then(r => r.text())
  .then(t => {
    const live = t.trim();
    const url = new URL(location);
    if (live && live !== BUILD) {
      if (url.searchParams.get("r") !== live) {
        url.searchParams.set("r", live);
        location.replace(url);
      }
    } else if (url.searchParams.has("r")) {
      url.searchParams.delete("r");
      history.replaceState(null, "", url);
    }
  })
  .catch(() => {});

fetch(`data/summaries.json?v=${BUILD}`)
  .then(r => r.json())
  .then(d => {
    PERF = d.perf;
    BALANCE = d.balance;

    const ates = [...new Set(PERF.map(r => Number(r.ate_exp)))].sort();
    fillSelect("sel-ate", ates, ates.map(a => `ln ${a}`));
    $("sel-ate").value = "1.1";

    const mechs = [...new Set(PERF.map(r => r.mech))].sort();
    fillSelect("sel-mech", mechs);
    $("sel-mech").value = "complete";

    const dgms = [...new Set(PERF.map(r => r.dgm))];
    fillChecks("chk-dgm", dgms, dgms.map(prettyDgm), ["nb_bin"]);

    refreshMethodChecks();

    $("sel-ate").addEventListener("change", update);
    $("sel-mech").addEventListener("change", update);
    $("sel-phi").addEventListener("change", update);
    $("sel-weight").addEventListener("change", update);
    $("sel-view").addEventListener("change", () => { refreshMethodChecks(); update(); });
    $("btn-csv").addEventListener("click", downloadCsv);
    $("btn-plot").addEventListener("click", downloadPlot);
    document.querySelectorAll(".tab").forEach(el =>
      el.addEventListener("click", () => activateTab(el.dataset.tab)));

    update();
  });
