"use strict";
const $ = id => document.getElementById(id);
const T = {
  snow: { v: "snow_pct", d: 0, unit: "%", rank: "Share of each country under snow, %", line: "Land under snow, %" },
  rain: { v: "rain_mm", d: 1, unit: " mm", rank: "Average rain per country, mm", line: "Average rain per day, mm",
          steps: ["#2163A9", "#4F9CF1", "#80BBFF", "#ADD8FF", "#DCEEFF"], breaks: [5, 10, 20, 40] },
  sun:  { v: "sun_kwh", d: 1, unit: " kWh", rank: "Average solar energy per country, kWh per m²",
          line: "Average solar energy per day, kWh per m²",
          ramp: ["#262C35", "#5B2A3C", "#A83A32", "#EC7A1C", "#FFC53D", "#FFF6CF"] }
};
const S = { theme: "snow", i: 0, country: "Greece" };
let days, rows, dates, names, timer = null;

const D = iso => new Date(iso + "T00:00:00Z");
const fmt = (iso, o) => D(iso).toLocaleDateString("en-GB", { timeZone: "UTC", ...o });
const long = iso => fmt(iso, { weekday: "long", day: "numeric", month: "long", year: "numeric" });
const short = iso => fmt(iso, { day: "numeric", month: "short" });
const the = n => ["UK", "Netherlands"].includes(n) ? "the " + n : n;
const cap = s => s[0].toUpperCase() + s.slice(1);
const num = (x, d) => x > 0 && +x.toFixed(d) === 0 ? "<" + (10 ** -d).toFixed(d) : x.toFixed(d);
const el = (tag, cls, text) => { const e = document.createElement(tag); if (cls) e.className = cls; if (text != null) e.textContent = text; return e; };
const svg = (tag, a) => { const e = document.createElementNS("http://www.w3.org/2000/svg", tag); for (const k in a) e.setAttribute(k, a[k]); return e; };
const mapUrl = (t, i) => `days/${days[i].date}/${t}.webp`;

function mix(ramp, x) {
  x = Math.max(0, Math.min(1, x)) * (ramp.length - 1);
  const k = Math.min(Math.floor(x), ramp.length - 2), f = x - k;
  const c = h => [1, 3, 5].map(j => parseInt(h.slice(j, j + 2), 16)), a = c(ramp[k]), b = c(ramp[k + 1]);
  return `rgb(${a.map((v, j) => Math.round(v + (b[j] - v) * f)).join()})`;
}
const colour = v => S.theme === "snow" ? "#fff" : S.theme === "rain"
  ? T.rain.steps[T.rain.breaks.filter(b => v >= b).length] : mix(T.sun.ramp, v / days[S.i].sun_max);

// Headline and subtitle: the same wording as on the posters
function words(date) {
  const t = T[S.theme], day = rows.get(date), eu = day.get("Europe");
  const top = [...day].filter(([n]) => n !== "Europe").sort((a, b) => b[1][t.v] - a[1][t.v])[0];
  const before = rows.get(new Date(D(date) - 7 * 864e5).toISOString().slice(0, 10))?.get("Europe");
  const vs = k => { if (!before) return ""; const a = Math.round(eu[k]), b = Math.round(before[k]);
    return a === b ? " A week earlier it was the same." : ` A week earlier it was ${b}%.`; };
  if (S.theme === "snow") return [eu.snow_pct < 1 ? "Almost no snow in Europe" : `Snow covers ${Math.round(eu.snow_pct)}% of Europe`,
    `White is land under snow.${vs("snow_pct")}` + (top[1].snow_pct >= 1 ? ` The snowiest country is ${the(top[0])}, with ${Math.round(top[1].snow_pct)}% of its land covered.` : "")];
  if (S.theme === "rain") return [eu.rain_pct < 1 ? "A dry day in Europe" : `Rain fell on ${Math.round(eu.rain_pct)}% of Europe`,
    `At least 1 mm, by the ECMWF weather model.${vs("rain_pct")} The wettest country was ${the(top[0])}, with ${num(top[1].rain_mm, 1)} mm on average.`];
  return [`${cap(the(top[0]))} got the most sun`,
    `Solar energy reaching the ground, by the ECMWF weather model. ${cap(the(top[0]))} received ${num(top[1].sun_kwh, 1)} kWh per m², the European average was ${num(eu.sun_kwh, 1)}.`];
}

function legend() {
  const box = $("legend"); box.replaceChildren();
  if (S.theme === "snow") { box.append(el("span", "sw"), "Land under snow"); return; }
  const t = T[S.theme], ramp = el("div", "ramp"), ticks = el("div", "ticks");
  const tick = (x, s) => { const e = el("span", x === 0 ? "start" : "", s); e.style.left = x * 100 + "%"; ticks.append(e); };
  if (S.theme === "rain") {
    ramp.style.background = `linear-gradient(90deg,${t.steps.map((c, i) => `${c} ${i * 20}% ${i * 20 + 20}%`).join()})`;
    tick(0, "1"); t.breaks.forEach((b, i) => tick((i + 1) / 5, b)); box.append("mm of rain");
  } else {
    const m = days[S.i].sun_max, by = m > 5 ? 2 : 1;
    ramp.style.background = `linear-gradient(90deg,${t.ramp.join()})`;
    for (let k = 0; k <= m; k += by) tick(k / m, k);
    box.append("kWh per m²");
  }
  box.append(ramp, ticks);
}

function bars(date) {
  const t = T[S.theme], list = [...rows.get(date)].filter(([n]) => n !== "Europe").sort((a, b) => b[1][t.v] - a[1][t.v] || a[0].localeCompare(b[0]));
  const max = Math.max(list[0][1][t.v], 0.1), had = document.activeElement?.dataset?.c;
  $("bars").replaceChildren(...list.map(([n, r]) => {
    const li = el("li"), b = el("button"), cell = el("span"), bar = el("span", "bar");
    b.type = "button"; b.dataset.c = n; b.setAttribute("aria-pressed", n === S.country);
    bar.style.cssText = `display:block;width:${100 * r[t.v] / max}%;background:${colour(r[t.v])}`;
    cell.append(bar); b.append(el("span", "", n), cell, el("span", "val", num(r[t.v], t.d)));
    b.onclick = () => { S.country = n; draw(); };
    li.append(b); return li;
  }));
  if (had) document.querySelector(`#bars [data-c="${CSS.escape(had)}"]`)?.focus({ preventScroll: true });
}

function lines() {
  const t = T[S.theme], W = Math.max(320, $("chart").clientWidth), H = 220, m = { l: 38, r: 12, t: 14, b: 30 };
  const get = (d, n) => rows.get(d).get(n)[t.v], x0 = +D(dates[0]), x1 = +D(dates.at(-1));
  const top = Math.max(...dates.flatMap(d => [get(d, "Europe"), get(d, S.country)]), t.d ? 1 : 10);
  const step = [0.2, 0.5, 1, 2, 5, 10, 20, 25, 50].find(s => top / s <= 5) || 100, max = Math.ceil(top / step) * step;
  const x = d => m.l + (W - m.l - m.r) * (D(d) - x0) / ((x1 - x0) || 1), y = v => H - m.b - (H - m.t - m.b) * v / max;
  const g = svg("svg", { viewBox: `0 0 ${W} ${H}`, role: "img", "aria-label": `${t.line}: Europe and ${S.country}, ${short(dates[0])} to ${short(dates.at(-1))}` });
  const text = (a, s) => { const e = svg("text", a); e.textContent = s; g.append(e); };
  for (let v = 0; v <= max + 1e-9; v += step) {
    g.append(svg("line", { x1: m.l, x2: W - m.r, y1: y(v), y2: y(v), stroke: v ? "#232932" : "#4A525E" }));
    text({ x: m.l - 8, y: y(v) + 5, "text-anchor": "end" }, +v.toFixed(1));
  }
  const n = Math.min(W < 600 ? 4 : 7, dates.length);
  for (let k = 0; k < n; k++) { const d = dates[Math.round(k * (dates.length - 1) / Math.max(1, n - 1))];
    text({ x: x(d), y: H - 8, "text-anchor": k === 0 ? "start" : k === n - 1 ? "end" : "middle" }, short(d)); }
  const now = days[S.i].date;
  g.append(svg("line", { x1: x(now), x2: x(now), y1: m.t, y2: H - m.b, stroke: "#A9ACB3", "stroke-dasharray": "2 4" }));
  // a missing day breaks the line instead of being bridged
  const path = c => dates.map((d, i) => (i && D(d) - D(dates[i - 1]) === 864e5 ? "L" : "M") + x(d).toFixed(1) + " " + y(get(d, c)).toFixed(1)).join("");
  const accent = getComputedStyle(document.body).getPropertyValue("--accent");
  for (const [c, col] of [["Europe", "#7E858F"], [S.country, accent]]) {
    g.append(svg("path", { d: path(c), fill: "none", stroke: col, "stroke-width": 2, "stroke-linejoin": "round" }));
    g.append(svg("circle", { cx: x(now), cy: y(get(now, c)), r: 4.5, fill: col, stroke: "#0E1116", "stroke-width": 2 }));
  }
  const cross = svg("line", { y1: m.t, y2: H - m.b, stroke: "#ECE8E1", visibility: "hidden" }); g.append(cross);
  const near = e => { const r = g.getBoundingClientRect(), px = (e.clientX - r.left) * W / r.width;
    return dates.reduce((a, b) => Math.abs(x(b) - px) < Math.abs(x(a) - px) ? b : a); };
  g.onpointermove = e => {
    const d = near(e), tip = $("tip"), row = c => { const p = el("div"); p.append(el("b", "", num(get(d, c), t.d) + t.unit), c); return p; };
    cross.setAttribute("x1", x(d)); cross.setAttribute("x2", x(d)); cross.setAttribute("visibility", "visible");
    tip.replaceChildren(el("div", "d", fmt(d, { weekday: "short", day: "numeric", month: "short" })), row(S.country), row("Europe"));
    tip.hidden = false;
    tip.style.left = Math.min(e.clientX + 14, innerWidth - tip.offsetWidth - 8) + "px"; tip.style.top = e.clientY - tip.offsetHeight - 12 + "px";
  };
  g.onpointerleave = () => { cross.setAttribute("visibility", "hidden"); $("tip").hidden = true; };
  g.onclick = e => { const k = days.findIndex(q => q.date === near(e)); if (k >= 0) { stop(); S.i = k; draw(); } };
  $("chart").replaceChildren(g);
}

// Never leave an old map under a new headline: fade it out until the right one is there
function showMap(url) {
  const m = $("map");
  if (m.getAttribute("src") === url) return;
  m.onload = () => { m.classList.remove("wait"); ahead(); };
  m.onerror = () => { m.removeAttribute("src"); };
  m.src = url;
  m.classList.toggle("wait", !m.complete);
}
const asked = new Set();
function ahead() {                                        // the days beside this one, and the other two maps of the day
  for (const [t, i] of [[S.theme, S.i - 1], [S.theme, S.i + 1], ["snow", S.i], ["rain", S.i], ["sun", S.i]]) {
    if (i < 0 || i >= days.length || asked.has(mapUrl(t, i))) continue;
    asked.add(mapUrl(t, i)); new Image().src = mapUrl(t, i);
  }
}

function draw() {
  const day = days[S.i], [title, sub] = words(day.date), t = T[S.theme];
  document.body.dataset.theme = S.theme;
  document.querySelectorAll(".themes button").forEach(b => b.setAttribute("aria-pressed", b.dataset.t === S.theme));
  $("date").textContent = long(day.date); $("date").dateTime = day.date;
  $("latest").textContent = S.i === days.length - 1 ? "the last complete day" : "";
  $("title").textContent = title; $("sub").textContent = sub;
  showMap(mapUrl(S.theme, S.i));
  $("map").alt = `Map of Europe, ${S.theme}, ${long(day.date)}. ${title}.`;
  $("day").value = S.i; $("day").setAttribute("aria-valuetext", long(day.date));
  $("ranktitle").textContent = t.rank; $("linetitle").textContent = t.line;
  $("country").value = S.country; $("ctname").textContent = S.country;
  legend(); bars(day.date); lines();
  history.replaceState(null, "", `#${S.theme}/${S.i === days.length - 1 ? "latest" : day.date}/${encodeURIComponent(S.country)}`);
}

const load = i => new Promise(ok => { const p = new Image(); p.onload = p.onerror = ok; p.src = mapUrl(S.theme, i); });
function stop() { clearTimeout(timer); timer = null; $("play").textContent = "Play"; }
async function step() {                                   // waits for each map, so slow connections never show a wrong one
  const token = timer, next = S.i + 1;
  if (next >= days.length) return stop();
  await load(next);
  if (timer !== token) return;
  S.i = next; draw();
  if (S.i + 1 < days.length) load(S.i + 1);
  timer = setTimeout(step, 550);
}
$("play").onclick = () => { if (timer) return stop(); if (S.i === days.length - 1) { S.i = 0; draw(); } $("play").textContent = "Pause"; timer = setTimeout(step, 550); };
$("day").oninput = e => { stop(); S.i = +e.target.value; draw(); };
$("country").onchange = e => { S.country = e.target.value; draw(); };
document.querySelectorAll(".themes button").forEach(b => b.onclick = () => { S.theme = b.dataset.t; draw(); });

function fromHash() {
  const [t, d, c] = location.hash.slice(1).split("/").map(decodeURIComponent);
  if (T[t]) S.theme = t;
  const k = days.findIndex(q => q.date === d); S.i = k >= 0 ? k : days.length - 1;
  if (names.includes(c)) S.country = c;
}

(async () => {
  try {
    const ok = r => { if (!r.ok) throw Error(r.status); return r; };
    const [j, csv] = await Promise.all([fetch("days.json", { cache: "no-cache" }).then(ok).then(r => r.json()),
                                        fetch("history.csv", { cache: "no-cache" }).then(ok).then(r => r.text())]);
    const [head, ...body] = csv.trim().split(/\r?\n/).map(l => l.split(","));
    rows = new Map();
    for (const r of body) {
      if (!rows.has(r[0])) rows.set(r[0], new Map());
      rows.get(r[0]).set(r[1], Object.fromEntries(head.slice(2).map((h, i) => [h, +r[i + 2]])));
    }
    dates = [...rows.keys()].sort(); days = j.days.filter(d => rows.has(d.date));
    names = [...rows.get(dates.at(-1)).keys()].filter(n => n !== "Europe").sort();
    $("country").append(...names.map(n => new Option(n, n)));
    $("day").max = days.length - 1; $("first").textContent = short(days[0].date); $("last").textContent = short(days.at(-1).date);
    fromHash(); draw();
    addEventListener("hashchange", () => { stop(); fromHash(); draw(); });
    let w = innerWidth; addEventListener("resize", () => { if (innerWidth !== w) { w = innerWidth; lines(); } });
  } catch (e) {
    $("title").textContent = "The maps could not be loaded"; $("sub").textContent = "Please reload the page in a minute.";
    console.error(e);
  }
})();
