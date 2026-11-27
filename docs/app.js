const behaviourNotes = {
  reduce: {
    name: "Reduction",
    note: "The published abstract highlights minimalist values as a key correlate of reduction. That makes this behaviour distinct: it is about preventing demand, not choosing a different way to acquire or manage a product."
  },
  secondhand: {
    name: "Second-hand purchasing",
    note: "Household composition and lifestyle norms are associated with second-hand purchasing in the published abstract. In the project’s supplementary model, transaction-security concerns are a major barrier."
  },
  repair: {
    name: "Repair",
    note: "The paper highlights perceived product durability and age as important correlates. Repair depends on the product and on whether skills, services and trustworthy repairs are within reach."
  },
  share: {
    name: "Sharing",
    note: "Sharing is a distinct route to access rather than ownership. The paper’s headline findings emphasise heterogeneity across behaviours; do not assume repair or second-hand predictors automatically transfer to sharing."
  },
  donate: {
    name: "Donation",
    note: "The abstract reports weaker associations with attitudinal factors for donation. That leaves room to investigate practical handover, local networks and availability without treating those mechanisms as established causal effects."
  },
  upcycle: {
    name: "Upcycling",
    note: "Upcycling is the sixth domain named in the published article. The project’s local CE6 analysis files instead use the label “recycling”, so their CE6 numerical estimates are not shown as upcycling results."
  },
  recycle: {
    name: "Recycling · project files only",
    note: "Recycling is not listed as one of the six domains in the published abstract, which names upcycling. It appears in the local working outputs; figures shown here are clearly labelled as supplementary project analyses."
  }
};

const analysisData = window.CE_COMPANION_DATA;
const chartData = analysisData
  ? {
      main: analysisData.main.reduce((grouped, row) => {
        (grouped[row.outcome] ??= []).push(row);
        return grouped;
      }, {}),
      barriers: analysisData.barriers.reduce((grouped, row) => {
        (grouped[row.outcome] ??= []).push(row);
        return grouped;
      }, {})
    }
  : null;

const behaviourButtons = [...document.querySelectorAll(".behaviour-card")];
const behaviourNote = document.querySelector("#behaviour-note");
const behaviourSelect = document.querySelector("#result-behaviour");
const chartTitle = document.querySelector("#chart-title");
const chartSource = document.querySelector("#chart-source");
const chartCaption = document.querySelector("#chart-caption");
const chart = document.querySelector("#effect-chart");
const chartTableWrap = document.querySelector("#chart-table-wrap");
const scopeWarning = document.querySelector("#scope-warning");
const responseFrequency = document.querySelector("#response-frequency");
const frequencyStack = document.querySelector("#frequency-stack");
const frequencyLegend = document.querySelector("#frequency-legend");
let estimateType = "main";

function selectBehaviour(key) {
  const entry = behaviourNotes[key];
  if (!entry) return;
  behaviourButtons.forEach((button) => {
    const selected = button.dataset.behaviour === key;
    button.classList.toggle("is-selected", selected);
    button.setAttribute("aria-pressed", String(selected));
  });
  behaviourNote.innerHTML = `<span class="note-kicker">A closer look · ${entry.name}</span><p>${entry.note}</p>`;
}

function showChartMessage(message, caption) {
  chart.innerHTML = `<title id="chart-svg-title">No matching estimates</title><desc id="chart-svg-desc">${message}</desc><text class="chart-empty" x="30" y="165">${message}</text>`;
  chartCaption.textContent = caption;
  chartTableWrap.textContent = message;
}

function renderFrequencies(key) {
  const rows = analysisData?.frequencies.filter((row) => row.outcome === key) ?? [];
  responseFrequency.hidden = rows.length === 0;
  if (!rows.length) return;
  const colors = {
    Never: "#e27d52",
    Rarely: "#e6bb58",
    Sometimes: "#94b6a0",
    Often: "#214e3c"
  };
  frequencyStack.setAttribute(
    "aria-label",
    rows.map((row) => `${row.response}: ${row.weighted_percent.toFixed(1)}%`).join(", ")
  );
  frequencyStack.innerHTML = rows.map((row) =>
    `<span style="width:${row.weighted_percent}%;background:${colors[row.response]}" title="${row.response}: ${row.weighted_percent.toFixed(1)}%"></span>`
  ).join("");
  frequencyLegend.innerHTML = rows.map((row) =>
    `<span><i style="background:${colors[row.response]}"></i>${row.response} <strong>${row.weighted_percent.toFixed(1)}%</strong></span>`
  ).join("");
}

function renderChart() {
  const key = behaviourSelect.value;
  const selectedNote = behaviourNotes[key];
  const isSupplementary = estimateType === "barrier";
  chartTitle.textContent = selectedNote.name;
  chartSource.textContent = isSupplementary
    ? "Project analysis · survey-weighted binary model"
    : "Project analysis · survey-weighted ordinal socio-economic model";
  scopeWarning.hidden = key !== "upcycle" && key !== "recycle";
  renderFrequencies(key);

  if (key === "upcycle") {
    showChartMessage(
      "No local CE6 estimate labelled upcycling.",
      "The published paper names upcycling; the working files use CE6_recycle. No recycling estimate is relabelled here."
    );
    return;
  }

  if (!chartData) {
    showChartMessage(
      "The generated analysis data is unavailable.",
      "Run docs/analysis/companion_analysis.R from the project root to generate docs/data/results.js."
    );
    return;
  }
  const resultRows = (isSupplementary ? chartData.barriers : chartData.main)[key];
  const estimates = resultRows?.map((row) => ({
    label: row.predictor,
    or: row.odds_ratio,
    low: row.ci_low,
    high: row.ci_high,
    p: row.p_value,
    n: row.n
  }));
  if (!estimates) {
    showChartMessage(
      "No numerical estimate shown for this model and behaviour.",
      isSupplementary
        ? "The local supplementary barrier models cover second-hand purchasing, repair and recycling only."
        : "This behaviour is not numerically represented in the local working-results table shown here."
    );
    return;
  }

  const width = 760;
  const left = 230;
  const right = 28;
  const plotWidth = width - left - right;
  const top = 36;
  const rowHeight = 48;
  const height = Math.max(220, top + estimates.length * rowHeight + 42);
  const min = Math.log(0.03);
  const max = Math.log(22);
  const x = (value) => left + ((Math.log(value) - min) / (max - min)) * plotWidth;
  const ticks = [0.1, 0.25, 0.5, 1, 2, 5, 10, 20];
  const svg = [
    `<title id="chart-svg-title">${selectedNote.name}: odds ratio estimates</title>`,
    `<desc id="chart-svg-desc">${estimates.map((item) => `${item.label}, odds ratio ${item.or}${item.low ? `, 95% confidence interval ${item.low} to ${item.high}` : ""}`).join(". ")}.</desc>`,
    `<line class="chart-reference" x1="${x(1)}" y1="18" x2="${x(1)}" y2="${height - 29}"></line>`
  ];

  ticks.forEach((tick) => {
    if (tick < 0.03 || tick > 22) return;
    svg.push(`<line class="chart-grid" x1="${x(tick)}" y1="18" x2="${x(tick)}" y2="${height - 29}"></line>`);
    svg.push(`<text class="chart-tick" x="${x(tick)}" y="${height - 10}" text-anchor="middle">${tick}</text>`);
  });

  estimates.forEach((item, index) => {
    const y = top + index * rowHeight;
    svg.push(`<text class="chart-label" x="${left - 12}" y="${y + 4}" text-anchor="end">${item.label}</text>`);
    if (item.low !== undefined) {
      svg.push(`<line class="chart-ci" x1="${x(item.low)}" y1="${y}" x2="${x(item.high)}" y2="${y}"></line>`);
      svg.push(`<line class="chart-ci" x1="${x(item.low)}" y1="${y - 4}" x2="${x(item.low)}" y2="${y + 4}"></line>`);
      svg.push(`<line class="chart-ci" x1="${x(item.high)}" y1="${y - 4}" x2="${x(item.high)}" y2="${y + 4}"></line>`);
    }
    svg.push(`<circle class="chart-point" cx="${x(item.or)}" cy="${y}" r="5"><title>${item.label}: OR ${item.or.toFixed(2)}${item.low !== undefined ? `, 95% CI ${item.low.toFixed(2)}–${item.high.toFixed(2)}` : ""}</title></circle>`);
    svg.push(`<text class="chart-tick" x="${Math.min(x(item.or) + 10, width - 38)}" y="${y + 4}">${item.or.toFixed(2)}</text>`);
  });
  svg.push(`<text class="chart-tick" x="${left + plotWidth / 2}" y="${height + 12}" text-anchor="middle">Odds ratio · logarithmic scale</text>`);
  chart.setAttribute("viewBox", `0 0 ${width} ${height + 22}`);
  chart.innerHTML = svg.join("");

  const modelText = isSupplementary
    ? "Supplementary project estimates use a binary outcome (Never/Rarely vs Sometimes/Often)."
    : "Main project estimates use an ordinal outcome and the socio-economic predictor set.";
  const ce6Note = key === "recycle"
    ? " CE6 is labelled recycling in working files, not upcycling in the publication."
    : "";
  chartCaption.textContent = `${modelText} N = ${estimates[0].n}; bars show 95% design-based Wald intervals. OR < 1 means lower odds; OR > 1 means higher odds for the stated comparison or scale increase.${ce6Note}`;
  chartTableWrap.innerHTML = `<table><caption>Chart data: ${selectedNote.name}</caption><thead><tr><th>Predictor</th><th>Odds ratio</th><th>95% CI</th><th>p-value</th></tr></thead><tbody>${estimates.map((item) => `<tr><th>${item.label}</th><td>${item.or.toFixed(2)}</td><td>${item.low.toFixed(2)}–${item.high.toFixed(2)}</td><td>${item.p.toPrecision(3)}</td></tr>`).join("")}</tbody></table>`;
}

behaviourButtons.forEach((button) => {
  button.addEventListener("click", () => selectBehaviour(button.dataset.behaviour));
});

document.querySelectorAll("[data-estimate]").forEach((button) => {
  button.addEventListener("click", () => {
    estimateType = button.dataset.estimate;
    document.querySelectorAll("[data-estimate]").forEach((option) => {
      option.setAttribute("aria-pressed", String(option === button));
    });
    renderChart();
  });
});

behaviourSelect.addEventListener("change", renderChart);

const oddsInput = document.querySelector("#or-input");
const baselineInput = document.querySelector("#baseline-input");
const oddsValue = document.querySelector("#or-value");
const baselineValue = document.querySelector("#baseline-value");
const startingProbability = document.querySelector("#starting-probability");
const changedProbability = document.querySelector("#changed-probability");

function updateOddsTool() {
  const oddsRatio = Number(oddsInput.value);
  const baseline = Number(baselineInput.value) / 100;
  const baselineOdds = baseline / (1 - baseline);
  const changedOdds = baselineOdds * oddsRatio;
  const changed = changedOdds / (1 + changedOdds);
  oddsValue.value = oddsRatio.toFixed(2);
  oddsValue.textContent = oddsRatio.toFixed(2);
  baselineValue.value = `${Math.round(baseline * 100)}%`;
  baselineValue.textContent = `${Math.round(baseline * 100)}%`;
  startingProbability.textContent = `${Math.round(baseline * 100)}%`;
  changedProbability.textContent = `${Math.round(changed * 100)}%`;
}

oddsInput.addEventListener("input", updateOddsTool);
baselineInput.addEventListener("input", updateOddsTool);

selectBehaviour("reduce");
renderChart();
updateOddsTool();
