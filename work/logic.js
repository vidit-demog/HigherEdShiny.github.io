
const DATA = JSON.parse(document.getElementById('data-blob').textContent);
const { labels, var_titles, groups_meta, base, agg, analysis_vars } = DATA;
const groupKeys = Object.keys(groups_meta);

const palette = ['#5b8def','#f2994a','#4cc9a0','#e85d75','#9b7fe0','#f2c94c','#56ccf2','#bb86fc'];

function makeFilters() {
  const el = document.getElementById('groupFilters');
  groupKeys.forEach(g => {
    const meta = groups_meta[g];
    const lab = document.createElement('label');
    lab.innerHTML = `<input type="checkbox" class="grpChk" value="${g}" checked> ${meta.sample_label}`;
    el.appendChild(lab);
  });
}
makeFilters();

function selectedGroups() {
  return Array.from(document.querySelectorAll('.grpChk:checked')).map(c => c.value);
}
function isWeighted() { return document.getElementById('weightedToggle').checked; }
function excludeNA() { return document.getElementById('excludeNAToggle').checked; }

// sum category counts for a variable across selected groups
function sumVar(varName, groups, weighted) {
  const totals = {};
  groups.forEach(g => {
    const d = agg[varName][g];
    if (!d) return;
    Object.keys(d).forEach(cat => {
      const v = weighted ? d[cat].w : d[cat].n;
      totals[cat] = (totals[cat] || 0) + v;
    });
  });
  return totals;
}

function fmtNum(n) {
  if (n >= 1e6) return (n/1e6).toFixed(2) + 'M';
  if (n >= 1e3) return (n/1e3).toFixed(1) + 'K';
  return Math.round(n).toLocaleString();
}

let charts = {};
function upsertChart(id, config) {
  if (charts[id]) { charts[id].destroy(); }
  charts[id] = new Chart(document.getElementById(id), config);
}

function renderKPIs(groups, weighted) {
  let n = 0, w = 0;
  groups.forEach(g => { n += base[g].n; w += base[g].w; });

  // % currently taking courses (ACFPT in 1,2,3)
  const acfpt = sumVar('ACFPT', groups, weighted);
  const takingTotal = Object.keys(acfpt).filter(k => k !== '98' && k !== '97').reduce((s,k)=>s+acfpt[k],0);
  const overallTotal = Object.keys(acfpt).reduce((s,k)=>s+acfpt[k],0);
  const pctTaking = overallTotal > 0 ? (takingTotal/overallTotal*100) : 0;

  // % employer paid (of those with valid answer)
  const acccep = sumVar('ACCCEP', groups, weighted);
  const yesEmp = acccep['1'] || 0;
  const noEmp = acccep['0'] || 0;
  const pctEmp = (yesEmp+noEmp) > 0 ? (yesEmp/(yesEmp+noEmp)*100) : 0;

  const kpis = [
    { val: fmtNum(n), lbl: 'Respondents (unweighted N)' },
    { val: fmtNum(w), lbl: 'Weighted population estimate' },
    { val: pctTaking.toFixed(1) + '%', lbl: '% currently taking courses' },
    { val: pctEmp.toFixed(1) + '%', lbl: '% with costs paid by employer' },
  ];
  document.getElementById('kpiRow').innerHTML = kpis.map(k =>
    `<div class="kpi"><div class="val">${k.val}</div><div class="lbl">${k.lbl}</div></div>`
  ).join('');
}

function categoryChart(canvasId, varName, groups, weighted, excNA, type) {
  const totals = sumVar(varName, groups, weighted);
  let cats = Object.keys(totals);
  if (excNA) cats = cats.filter(c => c !== '98' && c !== '97');
  cats.sort((a,b) => totals[b]-totals[a]);
  const labs = cats.map(c => labels[varName][c] || c);
  const vals = cats.map(c => totals[c]);

  upsertChart(canvasId, {
    type: type,
    data: {
      labels: labs,
      datasets: [{
        data: vals,
        backgroundColor: type === 'pie' ? palette : palette[0],
        borderRadius: type === 'bar' ? 6 : 0,
        borderColor: type === 'pie' ? '#171e2e' : undefined,
        borderWidth: type === 'pie' ? 2 : 0,
      }]
    },
    options: {
      indexAxis: type === 'bar' ? 'y' : undefined,
      responsive: true,
      maintainAspectRatio: false,
      plugins: {
        legend: { display: type === 'pie', position: 'right', labels: { color: '#e7ecf6', font: {size: 11} } },
        tooltip: {
          callbacks: {
            label: ctx => `${ctx.label}: ${fmtNum(ctx.parsed.x ?? ctx.parsed.y ?? ctx.parsed)} (${weighted ? 'weighted' : 'n'})`
          }
        }
      },
      scales: type === 'bar' ? {
        x: { ticks: { color: '#9aa7c2', callback: v => fmtNum(v) }, grid: { color: '#262f45' } },
        y: { ticks: { color: '#e7ecf6', font: {size: 11} }, grid: { display: false } }
      } : undefined
    }
  });
}

function samplesChart(groups, weighted) {
  const allG = groupKeys;
  const vals = allG.map(g => weighted ? base[g].w : base[g].n);
  const bg = allG.map(g => groups.includes(g) ? palette[0] : '#2b3450');
  upsertChart('chartSamples', {
    type: 'bar',
    data: {
      labels: allG.map(g => groups_meta[g].sample_label),
      datasets: [{ data: vals, backgroundColor: bg, borderRadius: 6 }]
    },
    options: {
      responsive: true, maintainAspectRatio: false,
      plugins: { legend: { display: false }, tooltip: { callbacks: { label: ctx => fmtNum(ctx.parsed.y) } } },
      scales: {
        x: { ticks: { color: '#9aa7c2', font:{size:11} }, grid: { display: false } },
        y: { ticks: { color: '#9aa7c2', callback: v => fmtNum(v) }, grid: { color: '#262f45' } }
      }
    }
  });
}

function reasonsChart(groups, weighted, excNA) {
  const reasonVars = ['ACADV','ACCAR','ACCHG','ACINT','ACLIC','ACOTP','ACSKL'];
  const pct = reasonVars.map(v => {
    const t = sumVar(v, groups, weighted);
    const yes = t['1'] || 0, no = t['0'] || 0;
    return (yes+no) > 0 ? (yes/(yes+no)*100) : 0;
  });
  const labs = reasonVars.map(v => var_titles[v].replace('Reason: ',''));
  upsertChart('chartReasons', {
    type: 'bar',
    data: { labels: labs, datasets: [{ data: pct, backgroundColor: palette[2], borderRadius: 6 }] },
    options: {
      indexAxis: 'y',
      responsive: true, maintainAspectRatio: false,
      plugins: { legend: { display: false }, tooltip: { callbacks: { label: ctx => ctx.parsed.x.toFixed(1) + '%' } } },
      scales: {
        x: { min: 0, max: 100, ticks: { color: '#9aa7c2', callback: v => v+'%' }, grid: { color: '#262f45' } },
        y: { ticks: { color: '#e7ecf6', font:{size:11} }, grid: { display: false } }
      }
    }
  });
}

function acfptByYearChart(groups, weighted, excNA) {
  const years = [...new Set(groups.map(g => groups_meta[g].year))].sort();
  let cats = Object.keys(labels['ACFPT']);
  if (excNA) cats = cats.filter(c => c !== '98' && c !== '97');
  cats = cats.filter(c => ['1','2','3'].includes(c));

  const datasets = cats.map((c, i) => ({
    label: labels['ACFPT'][c],
    backgroundColor: palette[i],
    borderRadius: 6,
    data: years.map(y => {
      const gs = groups.filter(g => groups_meta[g].year === y);
      const t = sumVar('ACFPT', gs, weighted);
      return t[c] || 0;
    })
  }));

  upsertChart('chartACFPTbyYear', {
    type: 'bar',
    data: { labels: years.map(String), datasets },
    options: {
      responsive: true, maintainAspectRatio: false,
      plugins: {
        legend: { display: true, position: 'bottom', labels: { color: '#e7ecf6', font:{size:11} } },
        tooltip: { callbacks: { label: ctx => `${ctx.dataset.label}: ${fmtNum(ctx.parsed.y)}` } }
      },
      scales: {
        x: { ticks: { color: '#9aa7c2' }, grid: { display: false } },
        y: { ticks: { color: '#9aa7c2', callback: v => fmtNum(v) }, grid: { color: '#262f45' }, stacked: false }
      }
    }
  });
}

function renderAll() {
  const groups = selectedGroups();
  const weighted = isWeighted();
  const excNA = excludeNA();

  renderKPIs(groups, weighted);
  samplesChart(groups, weighted);
  categoryChart('chartACFPT', 'ACFPT', groups, weighted, excNA, 'pie');
  categoryChart('chartACDRG', 'ACDRG', groups, weighted, excNA, 'bar');
  categoryChart('chartNACEDMG', 'NACEDMG', groups, weighted, excNA, 'bar');
  categoryChart('chartACCCEP', 'ACCCEP', groups, weighted, excNA, 'pie');
  reasonsChart(groups, weighted, excNA);
  acfptByYearChart(groups, weighted, excNA);
}

document.addEventListener('change', e => {
  if (e.target.matches('.grpChk, #weightedToggle, #excludeNAToggle')) renderAll();
});

renderAll();
