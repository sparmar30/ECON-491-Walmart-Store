/* From Aisles to Algorithms · deck engine (no libraries, runs offline) */
(() => {
  const D = window.DECK_DATA;
  const stage = document.getElementById('stage');
  const slides = [...stage.querySelectorAll('.slide')];
  const NS = 'http://www.w3.org/2000/svg';
  const MODELS = ['Benchmark', 'Holiday', 'Lagged', 'LightGBM'];
  const COL = { Benchmark: '#9DB4CF', Holiday: '#76C043', Lagged: '#F47321', LightGBM: '#0071DC', actual: '#041F41' };
  const NAME = { Benchmark: 'OLS benchmark', Holiday: 'Holiday-window OLS', Lagged: 'Lagged OLS', LightGBM: 'LightGBM', actual: 'Actual' };
  const MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  const stores = D.storeRmse.stores;
  const storeLabel = s => s.replace('_', ' ');

  /* ---------- helpers ---------- */
  const fmt = n => Math.round(n).toLocaleString('en-US');
  const signed = (n, dec = 0) => (n < 0 ? '−' : n > 0 ? '+' : '') + Math.abs(n).toFixed(dec);
  const lin = (d0, d1, r0, r1) => v => r0 + (v - d0) / (d1 - d0) * (r1 - r0);
  function el(tag, attrs, parent) {
    const e = document.createElementNS(NS, tag);
    for (const k in attrs) {
      if (k === 'text') e.textContent = attrs[k];
      else if (k === 'style') e.setAttribute('style', attrs[k]);
      else e.setAttribute(k, attrs[k]);
    }
    if (parent) parent.appendChild(e);
    return e;
  }
  function frame(c) {
    c.innerHTML = '';
    const w = c.offsetWidth, h = c.offsetHeight;
    const svg = el('svg', { viewBox: `0 0 ${w} ${h}`, preserveAspectRatio: 'none' }, c);
    return { svg, w, h };
  }
  function niceStep(range, n) {
    const raw = range / n, p = Math.pow(10, Math.floor(Math.log10(raw)));
    const m = raw / p;
    return (m < 1.5 ? 1 : m < 3 ? 2 : m < 7 ? 5 : 10) * p;
  }
  const kfmt = v => v >= 1000 ? (v / 1000).toFixed(v % 1000 ? 1 : 0) + 'k' : String(v);
  function pathFrom(xs, ys) { return xs.map((x, i) => (i ? 'L' : 'M') + x.toFixed(1) + ' ' + ys[i].toFixed(1)).join(''); }
  function smoothPath(xs, ys) {
    let d = `M${xs[0].toFixed(1)} ${ys[0].toFixed(1)}`;
    for (let i = 1; i < xs.length; i++) {
      const x0 = xs[i - 1], y0 = ys[i - 1], x1 = xs[i], y1 = ys[i];
      const cx = (x0 + x1) / 2;
      d += `C${cx.toFixed(1)} ${y0.toFixed(1)} ${cx.toFixed(1)} ${y1.toFixed(1)} ${x1.toFixed(1)} ${y1.toFixed(1)}`;
    }
    return d;
  }
  function svgPoint(svg, evt, w, h) {
    const r = svg.getBoundingClientRect();
    return { x: (evt.clientX - r.left) / r.width * w, y: (evt.clientY - r.top) / r.height * h };
  }

  /* ---------- tooltip ---------- */
  const tip = document.getElementById('tip');
  function showTip(evt, html) { tip.innerHTML = html; tip.style.left = evt.clientX + 'px'; tip.style.top = evt.clientY + 'px'; tip.classList.add('on'); }
  function hideTip() { tip.classList.remove('on'); }
  const tipRow = (color, label, val) => `<div class="r"><span><i style="background:${color}"></i>${label}</span><span>${val}</span></div>`;

  /* ---------- charts ---------- */
  const charts = {};

  charts.thread = c => {
    const { svg, w, h } = frame(c);
    const raw = D.thread.slice(4), ho = D.threadHoldout;
    const v = raw.map((_, i) => { const a = Math.max(0, i - 4), b = Math.min(raw.length, i + 5); let s = 0; for (let j = a; j < b; j++) s += raw[j]; return s / (b - a); });
    const n = v.length;
    const top = c.closest('.end-thread') ? 24 : 56, bot = 18, pad = 24;
    const lo = Math.min(...v) * 0.92, hi = Math.max(...v) * 1.02;
    const x = lin(0, n - 1, pad, w - pad), y = lin(lo, hi, h - bot, top);
    const xs = v.map((_, i) => x(i)), ys = v.map(y);
    const grad = 'g' + Math.random().toString(36).slice(2, 7);
    const defs = el('defs', {}, svg);
    const lg = el('linearGradient', { id: grad, x1: 0, y1: 0, x2: 0, y2: 1 }, defs);
    el('stop', { offset: 0, 'stop-color': '#0071DC', 'stop-opacity': .18 }, lg);
    el('stop', { offset: 1, 'stop-color': '#0071DC', 'stop-opacity': 0 }, lg);
    const bx = x(n - ho);
    el('rect', { x: bx - 6, y: 0, width: w - bx + 6, height: h, fill: '#FFC220', 'fill-opacity': .22, class: 'fade-el', style: '--d:1.6s' }, svg);
    el('path', { d: pathFrom(xs, ys) + `L${xs[n - 1]} ${h}L${xs[0]} ${h}Z`, fill: `url(#${grad})`, class: 'fade-el', style: '--d:1.2s' }, svg);
    el('path', { d: pathFrom(xs.slice(0, n - ho + 1), ys.slice(0, n - ho + 1)), pathLength: 1, fill: 'none', stroke: '#0071DC', 'stroke-width': 2.5, 'stroke-linejoin': 'round', class: 'draw', style: '--d:.5s;--dur:2.2s' }, svg);
    el('path', { d: pathFrom(xs.slice(n - ho), ys.slice(n - ho)), pathLength: 1, fill: 'none', stroke: '#FFC220', 'stroke-width': 6, 'stroke-linecap': 'round', class: 'draw', style: '--d:2.5s;--dur:.7s' }, svg);
    el('circle', { cx: xs[n - 1], cy: ys[n - 1], r: 7, fill: '#041F41', stroke: '#FFC220', 'stroke-width': 3, class: 'pop-el', style: '--d:3s' }, svg);
  };

  charts.weekly = c => {
    const { svg, w, h } = frame(c);
    const lab = D.weekly.labels, v = D.weekly.values, n = v.length;
    const m = { l: 56, r: 16, t: 12, b: 34 };
    const hi = Math.ceil(Math.max(...v) / 10000) * 10000;
    const x = lin(0, n - 1, m.l, w - m.r), y = lin(0, hi, h - m.b, m.t);
    for (let t = 0; t <= hi; t += 10000) {
      el('line', { x1: m.l, x2: w - m.r, y1: y(t), y2: y(t), class: 'grid-l' }, svg);
      el('text', { x: m.l - 12, y: y(t) + 5, 'text-anchor': 'end', class: 'ax', text: kfmt(t) }, svg);
    }
    let lastYear = '';
    lab.forEach((d, i) => {
      const yr = d.slice(0, 4);
      if (yr !== lastYear && (i === 0 || d.slice(5, 7) === '01')) {
        el('text', { x: x(i), y: h - 8, class: 'ax', text: yr, 'text-anchor': i ? 'middle' : 'start' }, svg);
        lastYear = yr;
      }
    });
    const hs = lab.findIndex(d => d >= '2016-04-23');
    if (hs > 0) {
      el('rect', { x: x(hs), y: m.t, width: w - m.r - x(hs) + 8, height: h - m.b - m.t, fill: '#FFC220', 'fill-opacity': .28, rx: 6, class: 'fade-el', style: '--d:2.4s' }, svg);
      el('text', { x: x(hs) - 8, y: m.t + 16, 'text-anchor': 'end', class: 'axs', text: 'Holdout', style: 'font-weight:600;fill:#041F41', 'class': 'axs fade-el' }, svg).style.setProperty('--d', '2.6s');
    }
    const xs = v.map((_, i) => x(i)), ys = v.map(y);
    const defs = el('defs', {}, svg);
    const lg = el('linearGradient', { id: 'wkgrad', x1: 0, y1: 0, x2: 0, y2: 1 }, defs);
    el('stop', { offset: 0, 'stop-color': '#0071DC', 'stop-opacity': .2 }, lg);
    el('stop', { offset: 1, 'stop-color': '#0071DC', 'stop-opacity': .02 }, lg);
    el('path', { d: pathFrom(xs, ys) + `L${xs[n - 1]} ${y(0)}L${xs[0]} ${y(0)}Z`, fill: 'url(#wkgrad)', class: 'fade-el', style: '--d:1.6s' }, svg);
    el('path', { d: pathFrom(xs, ys), pathLength: 1, fill: 'none', stroke: '#0071DC', 'stroke-width': 2.5, 'stroke-linejoin': 'round', class: 'draw', style: '--d:.6s;--dur:2.4s' }, svg);
    const g = el('line', { y1: m.t, y2: h - m.b, class: 'guide', opacity: 0 }, svg);
    const dot = el('circle', { r: 6, fill: '#fff', stroke: '#0071DC', 'stroke-width': 3, opacity: 0 }, svg);
    const hot = el('rect', { x: m.l, y: 0, width: w - m.l - m.r, height: h - m.b, class: 'hot' }, svg);
    hot.addEventListener('mousemove', e => {
      const p = svgPoint(svg, e, w, h);
      const i = Math.max(0, Math.min(n - 1, Math.round((p.x - m.l) / (w - m.l - m.r) * (n - 1))));
      g.setAttribute('x1', xs[i]); g.setAttribute('x2', xs[i]); g.setAttribute('opacity', 1);
      dot.setAttribute('cx', xs[i]); dot.setAttribute('cy', ys[i]); dot.setAttribute('opacity', 1);
      const [yy, mm, dd] = lab[i].split('-');
      showTip(e, `<b>Week of ${MONTHS[+mm - 1]} ${+dd}, ${yy}</b><br>${fmt(v[i])} units per day`);
    });
    hot.addEventListener('mouseleave', () => { g.setAttribute('opacity', 0); dot.setAttribute('opacity', 0); hideTip(); });
  };

  charts.weekday = c => {
    const { svg, w, h } = frame(c);
    const lab = D.weekday.labels, v = D.weekday.values;
    const m = { l: 8, r: 8, t: 36, b: 34 };
    const hi = 50000, y = lin(0, hi, h - m.b, m.t);
    const bw = (w - m.l - m.r) / lab.length;
    [10000, 20000, 30000, 40000].forEach(t => el('line', { x1: m.l, x2: w - m.r, y1: y(t), y2: y(t), class: 'grid-l' }, svg));
    v.forEach((val, i) => {
      const wk = i >= 5, x0 = m.l + i * bw + bw * .14, bwid = bw * .72;
      const r = el('rect', { x: x0, y: y(val), width: bwid, height: y(0) - y(val), rx: 12, fill: wk ? '#FFC220' : '#B7D5F4', class: 'bar-v bar-hit', style: `--d:${.5 + i * .08}s` }, svg);
      r.addEventListener('mousemove', e => showTip(e, `<b>${lab[i]}</b><br>${fmt(val)} units, median day`));
      r.addEventListener('mouseleave', hideTip);
      el('text', { x: x0 + bwid / 2, y: y(val) - 12, 'text-anchor': 'middle', class: 'vl fade-el', style: `--d:${1.1 + i * .08}s`, text: (val / 1000).toFixed(1) + 'k' }, svg);
      el('text', { x: x0 + bwid / 2, y: h - 8, 'text-anchor': 'middle', class: wk ? 'lbl-b' : 'ax', text: lab[i] }, svg);
    });
    el('line', { x1: m.l, x2: w - m.r, y1: y(0), y2: y(0), class: 'zero-l' }, svg);
  };

  const EVT = { 'Christmas': 'Christmas', 'OrthodoxEaster + Easter': 'Easter + Orthodox Easter', 'Thanksgiving': 'Thanksgiving', 'NewYear': 'New Year', "Mother's day": "Mother's Day", 'ColumbusDay': 'Columbus Day', 'OrthodoxEaster': 'Orthodox Easter', 'LaborDay': 'Labor Day' };
  charts.events = c => {
    const { svg, w, h } = frame(c);
    const lab = D.events.labels, v = D.events.values;
    const m = { l: 196, r: 72, t: 6, b: 6 };
    const x = lin(-3600, 1100, m.l, w - m.r), x0 = x(0);
    const bh = (h - m.t - m.b) / lab.length;
    v.forEach((val, i) => {
      const yy = m.t + i * bh, hh = bh * .62, yc = yy + bh / 2;
      const neg = val < 0;
      const r = el('rect', { x: neg ? x(val) : x0, y: yc - hh / 2, width: Math.abs(x(val) - x0), height: hh, rx: 8, fill: neg ? '#F47321' : '#76C043', class: (neg ? 'bar-hn' : 'bar-h') + ' bar-hit', style: `--d:${.5 + i * .07}s` }, svg);
      r.addEventListener('mousemove', e => showTip(e, `<b>${EVT[lab[i]] || lab[i]}</b><br>${signed(val)} units vs. a normal ${'same weekday'}`));
      r.addEventListener('mouseleave', hideTip);
      el('text', { x: m.l - 16, y: yc + 5, 'text-anchor': 'end', class: 'lbl', text: EVT[lab[i]] || lab[i] }, svg);
      el('text', { x: neg ? x(val) - 10 : x(val) + 10, y: yc + 5, 'text-anchor': neg ? 'end' : 'start', class: 'vl fade-el', style: `--d:${1.3 + i * .07}s`, text: signed(val).replace(/(\d)(\d{3})$/, '$1,$2') }, svg);
    });
    // labels of negative bars sit left of the bar, which collides with category names for the longest bars; move them inside
    svg.querySelectorAll('text.vl').forEach(t => {
      const xv = +t.getAttribute('x');
      if (t.getAttribute('text-anchor') === 'end' && xv < m.l + 60) { t.setAttribute('x', xv + 20); t.setAttribute('text-anchor', 'start'); t.style.fill = '#041F41'; }
    });
    el('line', { x1: x0, x2: x0, y1: 0, y2: h, class: 'zero-l' }, svg);
  };

  charts.overall = c => {
    const { svg, w, h } = frame(c);
    const m = { l: 0, r: 90, t: 8, b: 8 };
    const x = lin(0, 1300, m.l, w - m.r);
    const rowH = (h - m.t - m.b) / 4;
    MODELS.forEach((k, i) => {
      const val = D.overall[k], yy = m.t + i * rowH, win = k === 'LightGBM';
      el('text', { x: 0, y: yy + 26, class: win ? 'lbl-b' : 'lbl', text: NAME[k], style: 'font-size:18px' }, svg);
      const bh = Math.min(64, rowH - 54);
      const r = el('rect', { x: 0, y: yy + 40, width: x(val), height: bh, rx: 14, fill: COL[k], class: 'bar-h bar-hit', style: `--d:${.5 + i * .15}s` }, svg);
      r.addEventListener('mousemove', e => showTip(e, `<b>${NAME[k]}</b><br>Holdout RMSE ${val.toFixed(1)}`));
      r.addEventListener('mouseleave', hideTip);
      el('text', { x: x(val) + 14, y: yy + 40 + bh / 2 + 9, class: 'vl-big fade-el', style: `--d:${1.3 + i * .15}s;${win ? 'fill:#0071DC' : ''}`, text: fmt(val) }, svg);
    });
  };

  /* grouped bars with model toggles */
  const storeState = new Set(MODELS);
  charts.storeBars = c => {
    const { svg, w, h } = frame(c);
    const ms = MODELS.filter(k => storeState.has(k));
    const m = { l: 52, r: 8, t: 14, b: 36 };
    const hi = 2500, y = lin(0, hi, h - m.b, m.t);
    for (let t = 0; t <= hi; t += 500) {
      el('line', { x1: m.l, x2: w - m.r, y1: y(t), y2: y(t), class: 'grid-l' }, svg);
      el('text', { x: m.l - 12, y: y(t) + 5, 'text-anchor': 'end', class: 'ax', text: t.toLocaleString('en-US') }, svg);
    }
    const gw = (w - m.l - m.r) / stores.length, inner = gw * .8, bw = ms.length ? Math.min(26, inner / ms.length - 3) : 0;
    stores.forEach((s, si) => {
      const gx = m.l + si * gw + (gw - (bw + 3) * ms.length + 3) / 2;
      ms.forEach((k, mi) => {
        const val = D.storeRmse.series[k][si];
        const r = el('rect', { x: gx + mi * (bw + 3), y: y(val), width: bw, height: y(0) - y(val), rx: Math.min(6, bw / 2), fill: COL[k], class: 'bar-v bar-hit', style: `--d:${.35 + si * .05 + mi * .03}s` }, svg);
        r.addEventListener('mousemove', e => {
          const rows = MODELS.map(mm => tipRow(COL[mm], NAME[mm], fmt(D.storeRmse.series[mm][si]))).join('');
          showTip(e, `<b>${storeLabel(s)} · holdout RMSE</b>${rows}`);
        });
        r.addEventListener('mouseleave', hideTip);
      });
      el('text', { x: m.l + si * gw + gw / 2, y: h - 8, 'text-anchor': 'middle', class: 'ax', text: storeLabel(s), style: 'fill:#1D1D1F;font-weight:500' }, svg);
    });
    el('line', { x1: m.l, x2: w - m.r, y1: y(0), y2: y(0), class: 'zero-l' }, svg);
  };

  charts.folds = c => {
    const { svg, w, h } = frame(c);
    const m = { l: 56, r: 190, t: 20, b: 40 };
    const lo = 500, hi = 1100;
    const x = lin(0, 2, m.l + 30, w - m.r), y = lin(lo, hi, h - m.b, m.t);
    for (let t = lo; t <= hi; t += 100) {
      el('line', { x1: m.l, x2: w - m.r + 20, y1: y(t), y2: y(t), class: 'grid-l' }, svg);
      el('text', { x: m.l - 12, y: y(t) + 5, 'text-anchor': 'end', class: 'ax', text: t.toLocaleString('en-US') }, svg);
    }
    ['Fold 1 · Feb', 'Fold 2 · Mar', 'Fold 3 · Apr'].forEach((t, i) => el('text', { x: x(i), y: h - 10, 'text-anchor': 'middle', class: 'ax', text: t, style: 'fill:#1D1D1F;font-weight:500' }, svg));
    const ends = MODELS.map(k => ({ k, y: y(D.folds[k][2]) }));
    // spread end labels so they never overlap
    ends.sort((a, b) => a.y - b.y);
    for (let i = 1; i < ends.length; i++) if (ends[i].y - ends[i - 1].y < 24) ends[i].y = ends[i - 1].y + 24;
    MODELS.forEach((k, mi) => {
      const v = D.folds[k], xs = v.map((_, i) => x(i)), ys = v.map(y), win = k === 'LightGBM';
      el('path', { d: pathFrom(xs, ys), pathLength: 1, fill: 'none', stroke: COL[k], 'stroke-width': win ? 5 : 3.5, 'stroke-linecap': 'round', 'stroke-linejoin': 'round', class: 'draw', style: `--d:${.5 + mi * .2}s;--dur:1.2s` }, svg);
      v.forEach((val, i) => {
        const p = el('circle', { cx: xs[i], cy: ys[i], r: win ? 8 : 6.5, fill: '#fff', stroke: COL[k], 'stroke-width': win ? 4 : 3, class: 'pop-el bar-hit', style: `--d:${.6 + mi * .2 + i * .35}s` }, svg);
        p.addEventListener('mousemove', e => showTip(e, `<b>${NAME[k]} · fold ${i + 1}</b><br>Validation RMSE ${fmt(val)}`));
        p.addEventListener('mouseleave', hideTip);
      });
      const end = ends.find(e => e.k === k);
      el('text', { x: w - m.r + 30, y: end.y + 5, class: win ? 'lbl-b' : 'lbl', text: `${NAME[k]}  ${fmt(v[2])}`, style: `fill:${win ? '#0071DC' : '#1D1D1F'}`, 'class': (win ? 'lbl-b' : 'lbl') + ' fade-el' }, svg).style.setProperty('--d', `${1.6 + mi * .2}s`);
    });
  };

  charts.fi = c => {
    const { svg, w, h } = frame(c);
    const P = { lag_7: 'Sales 7 days ago', lag_1: 'Sales 1 day ago', weekday_factorSaturday: 'Saturday', weighted_price: 'Weighted price', weekday_factorSunday: 'Sunday', weekday_factorFriday: 'Friday' };
    const lab = D.fi.labels, v = D.fi.values;
    const m = { l: 190, r: 80, t: 4, b: 4 };
    const x = lin(0, 65, m.l, w - m.r), rowH = (h - m.t - m.b) / lab.length;
    v.forEach((val, i) => {
      const yc = m.t + i * rowH + rowH / 2, bh = Math.min(52, rowH * .62), lag = i < 2;
      el('text', { x: m.l - 18, y: yc + 6, 'text-anchor': 'end', class: lag ? 'lbl-b' : 'lbl', text: P[lab[i]] || lab[i], style: 'font-size:17px' }, svg);
      el('rect', { x: m.l, y: yc - bh / 2, width: w - m.r - m.l, height: bh, rx: 12, fill: '#F2F3F5' }, svg);
      el('rect', { x: m.l, y: yc - bh / 2, width: Math.max(6, x(val) - m.l), height: bh, rx: 12, fill: lag ? '#0071DC' : '#78B9E7', class: 'bar-h', style: `--d:${.5 + i * .1}s` }, svg);
      el('text', { x: lag ? x(val) - 16 : Math.max(x(val), m.l + 6) + 12, y: yc + 7, 'text-anchor': lag ? 'end' : 'start', class: 'vl fade-el', style: `--d:${1.3 + i * .1}s;font-size:${lag ? 20 : 16}px;${lag ? 'fill:#fff' : ''}`, text: val.toFixed(1) + '%' }, svg);
    });
  };

  /* forecast line chart: actual vs any set of models */
  function dayOfWeek(md) { const [mm, dd] = md.split('-').map(Number); return new Date(2016, mm - 1, dd).getDay(); }
  function drawForecast(c, store, models, opts = {}) {
    const { svg, w, h } = frame(c);
    const F = D.forecasts[store], dates = F.dates, n = dates.length;
    const series = ['actual', ...models];
    const all = series.flatMap(k => F[k]);
    const step = niceStep(Math.max(...all) - Math.min(...all), 5);
    const lo = Math.floor(Math.min(...all) * .94 / step) * step, hi = Math.ceil(Math.max(...all) * 1.03 / step) * step;
    const m = { l: 60, r: 16, t: 14, b: 36 };
    const x = lin(0, n - 1, m.l + 10, w - m.r - 10), y = lin(lo, hi, h - m.b, m.t);
    const bw = (x(1) - x(0));
    dates.forEach((d, i) => {
      const dw = dayOfWeek(d);
      if (dw === 6) el('rect', { x: x(i) - bw / 2, y: m.t, width: bw * 2, height: h - m.b - m.t, fill: '#FFF6D9', rx: 8 }, svg);
    });
    for (let t = lo; t <= hi + 1; t += step) {
      el('line', { x1: m.l, x2: w - m.r, y1: y(t), y2: y(t), class: 'grid-l' }, svg);
      el('text', { x: m.l - 12, y: y(t) + 5, 'text-anchor': 'end', class: 'ax', text: t.toLocaleString('en-US') }, svg);
    }
    dates.forEach((d, i) => {
      if (i % 7 === 0) { const [mm, dd] = d.split('-').map(Number); el('text', { x: x(i), y: h - 8, 'text-anchor': 'middle', class: 'ax', text: `${MONTHS[mm - 1]} ${dd}` }, svg); }
    });
    const xs = dates.map((_, i) => x(i));
    if (models.includes('Benchmark') && opts.gap) {
      const top = F.actual.map(y), bot = F.Benchmark.map(y);
      const d = pathFrom(xs, top) + xs.slice().reverse().map((xx, j) => `L${xx.toFixed(1)} ${bot[n - 1 - j].toFixed(1)}`).join('') + 'Z';
      el('path', { d, fill: '#F47321', 'fill-opacity': .14, class: 'fade-el', style: `--d:${opts.delay ?? 1.6}s` }, svg);
    }
    const base = opts.delay ?? .5;
    series.forEach((k, si) => {
      const ys = F[k].map(y), isA = k === 'actual';
      el('path', {
        d: smoothPath(xs, ys), pathLength: 1, fill: 'none', stroke: COL[k], 'stroke-width': isA ? 3.5 : 3,
        'stroke-linecap': 'round', 'stroke-linejoin': 'round',
        opacity: opts.ghost === k ? .55 : 1, class: 'draw', style: `--d:${base + si * .25}s;--dur:1.6s`
      }, svg);
    });
    // hover
    const g = el('line', { y1: m.t, y2: h - m.b, class: 'guide', opacity: 0 }, svg);
    const dots = series.map(k => el('circle', { r: 5, fill: '#fff', stroke: COL[k], 'stroke-width': 3, opacity: 0, 'pointer-events': 'none' }, svg));
    const hot = el('rect', { x: m.l, y: 0, width: w - m.l - m.r, height: h - m.b, class: 'hot' }, svg);
    hot.addEventListener('mousemove', e => {
      const p = svgPoint(svg, e, w, h);
      const i = Math.max(0, Math.min(n - 1, Math.round((p.x - x(0)) / bw)));
      g.setAttribute('x1', xs[i]); g.setAttribute('x2', xs[i]); g.setAttribute('opacity', 1);
      series.forEach((k, si) => { dots[si].setAttribute('cx', xs[i]); dots[si].setAttribute('cy', y(F[k][i])); dots[si].setAttribute('opacity', 1); });
      const [mm, dd] = dates[i].split('-').map(Number);
      const wd = ['Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat'][dayOfWeek(dates[i])];
      showTip(e, `<b>${wd}, ${MONTHS[mm - 1]} ${dd}</b>` + series.map(k => tipRow(COL[k], NAME[k], fmt(F[k][i]))).join(''));
    });
    hot.addEventListener('mouseleave', () => { g.setAttribute('opacity', 0); dots.forEach(d => d.setAttribute('opacity', 0)); hideTip(); });
  }

  const forecastState = {};
  charts.forecast = c => {
    const id = c.dataset.id;
    if (!forecastState[id]) forecastState[id] = new Set(c.dataset.models.split(','));
    drawForecast(c, c.dataset.store, MODELS.filter(k => forecastState[id].has(k)), { gap: 'gap' in c.dataset });
  };

  const play = { store: 'CA_2', model: 'LightGBM' };
  charts.playground = (c, fast) => {
    const ms = play.model === 'Benchmark' ? ['Benchmark'] : ['Benchmark', play.model];
    drawForecast(c, play.store, ms, { ghost: play.model === 'Benchmark' ? null : 'Benchmark', gap: false, delay: fast ? 0 : .5 });
  };

  /* ---------- chips, pickers and other widgets ---------- */
  function chipBar(container, set, onChange) {
    container.innerHTML = '';
    MODELS.forEach(k => {
      const b = document.createElement('button');
      b.className = 'chip' + (set.has(k) ? ' on' : '');
      b.style.setProperty('--c', COL[k]);
      b.innerHTML = `<i></i>${NAME[k]}`;
      b.setAttribute('aria-pressed', set.has(k));
      b.addEventListener('click', e => {
        e.stopPropagation();
        if (set.has(k)) { if (set.size > 1) set.delete(k); } else set.add(k);
        b.classList.toggle('on', set.has(k)); b.setAttribute('aria-pressed', set.has(k));
        onChange();
      });
      container.appendChild(b);
    });
  }

  function buildWins(box) {
    const rows = ['Holiday', 'Lagged', 'LightGBM'];
    box.innerHTML = rows.map((k, ri) => {
      const s = D.storeRmse.series;
      const f = stores.map((_, i) => s[k][i] < s.Benchmark[i]);
      const cnt = f.filter(Boolean).length;
      return `<div class="win-row" style="--c:${k === 'LightGBM' ? '#FFC220' : COL[k]}"><div class="wl"><span>${NAME[k]}</span><span>${cnt} of 10</span></div>
        <div class="dots">${f.map((on, i) => `<span class="${on ? 'f' : ''}" title="${storeLabel(stores[i])}" style="--d:${.7 + ri * .35 + i * .05}s"></span>`).join('')}</div></div>`;
    }).join('');
  }

  function buildTune(box) {
    const combos = [[7, 20], [15, 20], [7, 50], [15, 50]], rounds = [100, 300, 600];
    const best = Math.min(...D.tuning.map(r => r[1])), worst = Math.max(...D.tuning.map(r => r[1]));
    let html = `<div class="th">leaves · min<br>per leaf</div>` + combos.map(c => `<div class="th">${c[0]} · ${c[1]}</div>`).join('');
    rounds.forEach((rd, ri) => {
      html += `<div class="rh">${rd} rounds</div>`;
      combos.forEach((c, ci) => {
        const r = D.tuning.find(t => t[2] === c[0] && t[3] === c[1] && t[4] === rd);
        const a = (.08 + .5 * (worst - r[1]) / (worst - best)).toFixed(2);
        html += `<div class="cell${r[1] === best ? ' best' : ''}" style="--a:${a};--d:${.6 + ri * .15 + ci * .06}s" title="Config ${r[0]}">${r[1]}</div>`;
      });
    });
    box.innerHTML = html;
  }

  function buildPickers() {
    const sp = document.querySelector('[data-store-picker]'), mp = document.querySelector('[data-model-picker]');
    const c = document.querySelector('[data-chart=playground]');
    const redraw = () => {
      charts.playground(c, true);
      sp.querySelectorAll('button').forEach(b => b.classList.toggle('on', b.dataset.v === play.store));
      mp.querySelectorAll('button').forEach(b => b.classList.toggle('on', b.dataset.v === play.model));
      updatePlayStats(true);
    };
    sp.innerHTML = stores.map(s => `<button data-v="${s}">${storeLabel(s)}</button>`).join('');
    mp.innerHTML = MODELS.map(k => `<button data-v="${k}" style="--c:${COL[k]}"><i></i>${NAME[k]}</button>`).join('');
    sp.addEventListener('click', e => { const b = e.target.closest('button'); if (b) { play.store = b.dataset.v; redraw(); } });
    mp.addEventListener('click', e => { const b = e.target.closest('button'); if (b) { play.model = b.dataset.v; redraw(); } });
    sp.querySelectorAll('button').forEach(b => b.classList.toggle('on', b.dataset.v === play.store));
    mp.querySelectorAll('button').forEach(b => b.classList.toggle('on', b.dataset.v === play.model));
  }
  let playShown = 0;
  function updatePlayStats(animate) {
    const i = stores.indexOf(play.store);
    const rmse = D.storeRmse.series[play.model][i], bench = D.storeRmse.series.Benchmark[i];
    document.querySelector('[data-play-label]').textContent = `${NAME[play.model]} · ${storeLabel(play.store)}`;
    const big = document.querySelector('[data-play-rmse]');
    tween(animate ? playShown : 0, rmse, 700, v => big.textContent = fmt(v));
    playShown = rmse;
    const delta = document.querySelector('[data-play-delta]');
    if (play.model === 'Benchmark') delta.textContent = 'Baseline';
    else delta.textContent = signed((rmse / bench - 1) * 100, 1) + '%';
  }

  /* ---------- count-up numbers ---------- */
  const STATIC = /[?&]static/.test(location.search);
  function tween(from, to, dur, cb, delay = 0) {
    if (STATIC) { cb(to); return; }
    const t0 = performance.now() + delay;
    const tick = now => {
      const t = Math.min(1, Math.max(0, (now - t0) / dur));
      const e = 1 - Math.pow(1 - t, 3);
      cb(from + (to - from) * e);
      if (t < 1) requestAnimationFrame(tick);
    };
    requestAnimationFrame(tick);
  }
  function countText(el, v) {
    const dec = +(el.dataset.dec || 0);
    let s = Math.abs(v).toFixed(dec);
    if ('sep' in el.dataset) s = (+s).toLocaleString('en-US', { minimumFractionDigits: dec, maximumFractionDigits: dec });
    const neg = +el.dataset.count < 0;
    return (neg ? '−' : (el.dataset.prefix || '')) + s + (el.dataset.suffix || '');
  }
  function runCounts(slide) {
    slide.querySelectorAll('[data-count]').forEach(el => {
      const target = +el.dataset.count;
      const host = el.closest('[data-in]');
      const i = host ? +(getComputedStyle(host).getPropertyValue('--i') || 0) : 0;
      const delay = el.dataset.delay ? +el.dataset.delay : i * 90 + 300;
      el.textContent = countText(el, 0);
      tween(0, target, 1300, v => el.textContent = countText(el, v), delay);
    });
  }

  /* ---------- product boxes (shelves) ---------- */
  function rand(seed) { let s = seed; return () => (s = (s * 9301 + 49297) % 233280) / 233280; }
  const BOX = ['#FFC220', '#FFFFFF', '#78B9E7', '#041F41', '#F47321', '#76C043', '#0071DC'];
  function makeBox(color, w, h, d, rot = 0) {
    const b = document.createElement('div');
    b.className = 'box' + (color === '#041F41' || color === '#0071DC' ? ' dark' : color === '#FFFFFF' || color === '#FFC220' ? ' light' : '');
    b.style.cssText = `--w:${w}px;--h:${h}px;--bc:${color};--d:${d}s;--rot:${rot}deg;--rot0:${rot * 2 - 10}deg`;
    return b;
  }
  function buildSectionShelves() {
    document.querySelectorAll('[data-shelf]').forEach((sh, si) => {
      const r = rand(17 + si * 31), bg = getComputedStyle(sh.closest('.slide')).backgroundColor;
      let x = 0, k = 0;
      while (x < 1456 - 60) {
        let col = BOX[Math.floor(r() * BOX.length)];
        if (sameColor(col, bg)) col = '#FFFFFF';
        const w = 54 + Math.round(r() * 60), h = 60 + Math.round(r() * 90);
        sh.appendChild(makeBox(col, w, h, .45 + k * .06));
        x += w + 14; k++;
      }
    });
  }
  function sameColor(hex, rgb) {
    const n = parseInt(hex.slice(1), 16);
    return rgb.replace(/\s/g, '') === `rgb(${n >> 16},${(n >> 8) & 255},${n & 255})`;
  }
  function buildShelfTiles() {
    document.querySelectorAll('.plank').forEach((p, pi) => {
      const n = +p.dataset.boxes, r = rand(5 + pi * 13), over = p.classList.contains('over');
      const row = Math.min(n, 7);
      const tileI = +(getComputedStyle(p.closest('[data-in]')).getPropertyValue('--i') || 0);
      const base = tileI * .09 + .5 + (pi % 2) * .15;
      for (let i = 0; i < row; i++) {
        const col = BOX[(i + pi * 2) % BOX.length];
        p.appendChild(makeBox(col === '#FFFFFF' ? '#78B9E7' : col, 36 + Math.round(r() * 12), 46 + Math.round(r() * 28), base + i * .06));
      }
      if (over) {
        // stacked and toppling boxes on the overfull shelf
        [[30, 84, 8], [96, 92, -10], [176, 78, 14], [250, 88, -6]].forEach(([left, bottom, rot], j) => {
          const b = makeBox(BOX[(j * 3 + pi) % BOX.length] === '#FFFFFF' ? '#FFC220' : BOX[(j * 3 + pi) % BOX.length], 40, 42 + j * 4, base + .5 + j * .1, rot);
          b.classList.add('stack'); b.style.left = left + 'px'; b.style.bottom = (bottom - 80) + 'px'; b.style.marginBottom = '74px';
          p.appendChild(b);
        });
      }
    });
  }

  /* ---------- notes ---------- */
  function notesFor(slide) {
    const a = slide.querySelector('aside.notes');
    if (!a) return '';
    let t = a.dataset.mock ? (D.mock[+a.dataset.mock] || '') : a.textContent;
    if (a.dataset.part) {
      const cut = 'However, CA_3 presents a different situation.';
      const k = t.indexOf(cut);
      if (k >= 0) t = a.dataset.part === '0' ? t.slice(0, k) : t.slice(k);
    }
    return t.trim();
  }

  /* ---------- navigation ---------- */
  let cur = -1;
  const countEl = document.getElementById('count');
  const progressBar = document.querySelector('#progress .bar');
  const cart = document.querySelector('#progress .cart');
  const notesPanel = document.getElementById('notes-panel');
  const gridView = document.getElementById('grid-view');
  const mainCount = slides.findIndex(s => s.dataset.title.startsWith('Appendix'));

  function go(n) {
    n = Math.max(0, Math.min(slides.length - 1, n));
    if (n === cur) return;
    const prev = slides[cur];
    slides.forEach((s, i) => { s.classList.toggle('past', i < n); s.classList.toggle('active', i === n); });
    if (prev) {
      prev.classList.add('leaving');
      clearTimeout(prev._lt);
      prev._lt = setTimeout(() => prev.classList.remove('leaving'), 750);
    }
    const s = slides[n];
    clearTimeout(s._lt); s.classList.remove('leaving');
    cur = n;
    enter(s);
    const total = mainCount > 0 ? mainCount : slides.length;
    countEl.textContent = n < total ? `${n + 1} / ${total}` : `A${n - total + 1}`;
    const pct = Math.min(1, n / (total - 1)) * 100;
    progressBar.style.width = pct + '%';
    cart.style.left = `min(calc(100% - 12px), max(30px, ${pct}%))`;
    const bg = getComputedStyle(s).backgroundColor;
    document.body.style.backgroundColor = bg;
    document.body.classList.toggle('dark-slide', s.classList.contains('section') && !s.classList.contains('bg-orange'));
    if (notesPanel.classList.contains('open')) renderNotes();
    try { history.replaceState(null, '', '#' + (n + 1)); } catch (e) {}
  }
  function enter(s) {
    runCounts(s);
    if (s.querySelector('[data-play-rmse]')) { playShown = 0; updatePlayStats(false); }
    if (s.dataset.title === 'Thank you' && !STATIC) confetti(s);
  }
  function renderNotes() {
    const t = notesFor(slides[cur]);
    notesPanel.querySelector('.np-body').innerHTML = t ? t.split('\n').filter(Boolean).map(p => `<p>${p.replace(/</g, '&lt;')}</p>`).join('') : '<p>No notes for this slide</p>';
  }
  function toggleNotes(force) {
    const open = force ?? !notesPanel.classList.contains('open');
    notesPanel.classList.toggle('open', open);
    document.querySelector('[data-act=notes]').classList.toggle('on', open);
    if (open) renderNotes();
  }
  const SECTION_COLOR = i => {
    const t = slides[i].dataset.title;
    if (t.startsWith('Appendix')) return '#86868B';
    if (i < 2) return '#041F41';
    if (i < 5) return '#0071DC';
    if (i < 9) return '#2A8703';
    if (i < 18) return '#F47321';
    return '#041F41';
  };
  function buildGrid() {
    gridView.querySelector('.gv-inner').innerHTML = slides.map((s, i) =>
      `<button class="gv-card" data-i="${i}" style="--c:${SECTION_COLOR(i)}"><span>${i < mainCount ? i + 1 : 'A' + (i - mainCount + 1)}</span><b>${s.dataset.title}</b></button>`).join('');
    gridView.addEventListener('click', e => {
      const b = e.target.closest('.gv-card');
      if (b) { toggleGrid(false); go(+b.dataset.i); }
      else toggleGrid(false);
    });
  }
  function toggleGrid(force) {
    const open = force ?? !gridView.classList.contains('open');
    gridView.classList.toggle('open', open);
    gridView.querySelectorAll('.gv-card').forEach((c, i) => c.classList.toggle('cur', i === cur));
  }
  function toggleFull() {
    if (document.fullscreenElement) document.exitFullscreen();
    else { try { document.documentElement.requestFullscreen?.()?.catch(() => {}); } catch (e) {} }
  }

  function confetti(s) {
    s.querySelector('.confetti')?.remove();
    const box = document.createElement('div');
    box.className = 'confetti';
    const r = rand(Date.now() % 9973);
    for (let i = 0; i < 70; i++) {
      const p = document.createElement('i');
      p.style.cssText = `left:${r() * 100}%;--bc:${BOX[Math.floor(r() * BOX.length)] === '#FFFFFF' ? '#FFC220' : BOX[Math.floor(r() * BOX.length)]};--t:${2.4 + r() * 2}s;--d:${.4 + r() * 1.4}s;--dx:${(r() - .5) * 240}px;--r:${(r() - .5) * 1080}deg;width:${8 + r() * 8}px;height:${10 + r() * 10}px`;
      box.appendChild(p);
    }
    s.appendChild(box);
    setTimeout(() => box.remove(), 7000);
  }

  /* ---------- input ---------- */
  document.addEventListener('keydown', e => {
    if (e.metaKey || e.ctrlKey || e.altKey) return;
    dock.classList.add('idle');
    const k = e.key;
    if (['ArrowRight', 'PageDown', ' ', 'Enter'].includes(k)) { if (k === 'Enter' && document.activeElement !== document.body) return; e.preventDefault(); go(cur + 1); }
    else if (['ArrowLeft', 'PageUp', 'Backspace'].includes(k)) { e.preventDefault(); go(cur - 1); }
    else if (k === 'Home') go(0);
    else if (k === 'End') go(mainCount > 0 ? mainCount - 1 : slides.length - 1);
    else if (k === 'g' || k === 'G') toggleGrid();
    else if (k === 'n' || k === 'N') toggleNotes();
    else if (k === 'f' || k === 'F') toggleFull();
    else if (k === 'Escape') { toggleGrid(false); toggleNotes(false); }
  });
  document.getElementById('dock').addEventListener('click', e => {
    const a = e.target.closest('button')?.dataset.act;
    if (a === 'prev') go(cur - 1);
    else if (a === 'next') go(cur + 1);
    else if (a === 'grid') toggleGrid();
    else if (a === 'notes') toggleNotes();
    else if (a === 'full') toggleFull();
    e.currentTarget.querySelector('button:focus')?.blur();
  });
  let tx = null;
  document.addEventListener('touchstart', e => { tx = e.touches[0].clientX; }, { passive: true });
  document.addEventListener('touchend', e => {
    if (tx == null) return;
    const dx = e.changedTouches[0].clientX - tx;
    if (Math.abs(dx) > 50) go(cur + (dx < 0 ? 1 : -1));
    tx = null;
  });
  document.querySelectorAll('[data-go]').forEach(b => b.addEventListener('click', () => go(+b.dataset.go - 1)));
  document.querySelectorAll('.flip').forEach(f => f.addEventListener('click', () => f.classList.toggle('on')));

  const dock = document.getElementById('dock');
  let idleT;
  const wake = () => { dock.classList.remove('idle'); clearTimeout(idleT); idleT = setTimeout(() => { if (!dock.matches(':hover')) dock.classList.add('idle'); }, 2600); };
  document.addEventListener('mousemove', wake);

  /* ---------- layout ---------- */
  function fit() {
    const s = Math.min(innerWidth / 1600, innerHeight / 900);
    stage.style.setProperty('--s', s);
  }
  addEventListener('resize', fit);
  addEventListener('hashchange', () => { const n = parseInt(location.hash.slice(1), 10); if (Number.isFinite(n)) go(n - 1); });

  function init() {
    if (STATIC) document.body.classList.add('static');
    fit();
    buildSectionShelves();
    buildShelfTiles();
    document.querySelectorAll('[data-chart]').forEach(c => {
      const kind = c.dataset.chart;
      if (charts[kind]) charts[kind](c);
    });
    const sb = document.querySelector('[data-chips=storeBars]');
    chipBar(sb, storeState, () => charts.storeBars(document.querySelector('[data-chart=storeBars]')));
    document.querySelectorAll('[data-chart=forecast]').forEach(c => {
      const bar = document.querySelector(`[data-chips=${c.dataset.id}]`);
      if (bar) chipBar(bar, forecastState[c.dataset.id], () => charts.forecast(c));
    });
    buildWins(document.querySelector('[data-wins]'));
    buildTune(document.querySelector('[data-tune]'));
    buildPickers();
    buildGrid();
    const start = parseInt(location.hash.slice(1), 10);
    go(Number.isFinite(start) ? start - 1 : 0);
    wake();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})();
