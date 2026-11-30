/*
 * GAIN 2026 submissions dashboard, as an embeddable module.
 * Recreates https://egrisstats.github.io/GAIN-story/dashboard/ (repo mitrovif/GAIN-story, folder dashboard/).
 *
 *   window.GainDash.render(el, data, opts)
 *     el   : an element to draw into (fully redrawn on every call)
 *     data : { rows: [...], feed_latest: "2026-11-27T17:14:11Z", built_at: "..." }
 *     opts : { openConversation: function (threadId) {} }   (optional)
 *
 * Plain ES5 + Promise. The map lazily loads d3 v7, topojson-client and world-atlas 110m from jsdelivr;
 * everything else is drawn without libraries. All row values are treated as untrusted text.
 */
(function (root) {
  'use strict';

  // ---------------------------------------------------------------- constants
  var CDN = {
    // bundled next to the page (claude.ai blocks outside CDNs for this artifact)
    d3: 'vendor/d3.min.js',
    topo: 'vendor/topojson-client.min.js',
    world: 'vendor/countries-110m.json'
  };
  var DAY = 864e5;
  var OPEN = Date.UTC(2026, 10, 3);                 // 3 Nov 2026, launch email
  var DEADLINE = Date.UTC(2026, 10, 22, 23, 59);   // 22 Nov 2026
  var BENCH = { total: 117, C: 63, I: 54, useC: 81, useI: 74 };   // GAIN 2025
  var MILESTONES = [['2026-11-03', 'Launch'], ['2026-11-11', 'Mid-way post'], ['2026-11-16', '1 week left'], ['2026-11-22', 'Deadline']];
  // daily submission counts of GAIN 2023-2025 (dashboard/data/gain_history.json); open = survey day 1
  // who reported an example in GAIN 2023-2025 (dashboard/data/gain_past.json)
  // the five GAIN regions of the story: countries of world-atlas 110m (plus small ones) by centroid in the story's region outlines
  var HISTORY = {"2025":{"open":"2025-11-03","total":101,"daily":{"2025-10-30":2,"2025-11-03":13,"2025-11-04":2,"2025-11-05":7,"2025-11-06":3,"2025-11-07":2,"2025-11-09":1,"2025-11-10":5,"2025-11-11":7,"2025-11-12":2,"2025-11-13":8,"2025-11-14":5,"2025-11-17":1,"2025-11-18":2,"2025-11-19":1,"2025-11-20":3,"2025-11-21":6,"2025-11-22":1,"2025-11-23":4,"2025-11-24":6,"2025-11-25":4,"2025-11-27":2,"2025-11-28":2,"2025-11-30":1,"2025-12-01":3,"2025-12-02":2,"2025-12-03":1,"2025-12-04":1,"2025-12-05":1,"2025-12-11":1,"2025-12-15":1,"2026-01-14":1}},"2024":{"open":"2024-11-18","total":125,"daily":{"2024-11-18":11,"2024-11-19":16,"2024-11-20":8,"2024-11-21":2,"2024-11-22":4,"2024-11-25":16,"2024-11-26":5,"2024-11-27":2,"2024-11-28":3,"2024-11-29":4,"2024-12-02":9,"2024-12-03":5,"2024-12-04":4,"2024-12-05":1,"2024-12-06":5,"2024-12-07":5,"2024-12-09":10,"2024-12-10":1,"2024-12-12":1,"2024-12-13":1,"2024-12-17":1,"2024-12-30":1,"2025-01-10":1,"2025-01-14":1,"2025-01-16":1,"2025-01-18":1,"2025-01-20":2,"2025-01-21":1,"2025-02-01":1,"2025-03-03":1,"2025-03-04":1}},"2023":{"open":"2023-09-20","total":145,"daily":{"2023-09-20":7,"2023-09-21":5,"2023-09-22":6,"2023-09-24":1,"2023-09-25":2,"2023-09-26":2,"2023-09-27":4,"2023-09-28":7,"2023-09-29":5,"2023-10-02":7,"2023-10-03":2,"2023-10-04":7,"2023-10-05":14,"2023-10-06":11,"2023-10-07":2,"2023-10-08":2,"2023-10-09":16,"2023-10-10":15,"2023-10-11":2,"2023-10-12":5,"2023-10-13":4,"2023-10-14":1,"2023-10-16":8,"2023-10-17":1,"2023-10-24":1,"2023-10-26":2,"2023-11-01":1,"2023-11-06":1,"2023-11-21":1,"2024-02-06":3}}};
  var PAST = {"countries":{"Armenia":["2023","2025"],"Azerbaijan":["2024","2025"],"Bangladesh":["2025"],"Belarus":["2023","2024","2025"],"Belgium":["2023","2025"],"Belize":["2025"],"Burkina Faso":["2024","2025"],"Burundi":["2024"],"Cambodia":["2024"],"Cameroon":["2023","2025"],"Canada":["2023"],"Central African Republic":["2024","2025"],"Chad":["2025"],"Colombia":["2023","2024","2025"],"Côte d'Ivoire":["2025"],"Democratic Republic of the Congo":["2023","2025"],"Djibouti":["2024","2025"],"Egypt":["2025"],"El Salvador":["2025"],"Estonia":["2023"],"Ethiopia":["2024","2025"],"Finland":["2023"],"France":["2023","2024"],"Georgia":["2024"],"Germany":["2023","2024","2025"],"Ghana":["2024"],"Greece":["2023","2024"],"Haiti":["2025"],"Honduras":["2024","2025"],"Hungary":["2023"],"Indonesia":["2024","2025"],"Iraq":["2024","2025"],"Italy":["2023","2024","2025"],"Jordan":["2023","2024","2025"],"Kazakhstan":["2023"],"Kenya":["2024","2025"],"Kosovo*":["2024"],"Kyrgyzstan":["2023","2025"],"Laos":["2023"],"Lebanon":["2023","2024"],"Liberia":["2025"],"Liechtenstein":["2023","2025"],"Malawi":["2024"],"Mali":["2024","2025"],"Marshall Islands":["2024"],"Mauritania":["2024","2025"],"Mexico":["2024","2025"],"Morocco":["2024"],"Mozambique":["2024"],"Netherlands":["2023","2025"],"Nigeria":["2024","2025"],"Norway":["2023","2024","2025"],"Panama":["2024"],"Peru":["2023"],"Philippines":["2024"],"Poland":["2023","2024","2025"],"Republic of Moldova":["2024"],"Rwanda":["2023","2024"],"Slovenia":["2024","2025"],"Somalia":["2023","2024"],"South Africa":["2023","2024","2025"],"South Sudan":["2023","2025"],"Spain":["2023"],"Sri Lanka":["2024"],"State of Palestine":["2024","2025"],"Sudan":["2024"],"Sweden":["2024"],"Switzerland":["2023"],"Thailand":["2024","2025"],"Turkmenistan":["2023"],"Türkiye":["2023","2024"],"Uganda":["2024","2025"],"United Kingdom":["2023","2024","2025"],"Yemen":["2024"],"Zimbabwe":["2024"]},"orgs":{"AFRICAN UNION (AU)":["2025"],"ASIAN DEVELOPMENT BANK (ADB)":["2025"],"CENTRAL AGENCY FOR PUBLIC MOBILIZATION AND STATISTICS, EGYPT":["2023"],"COMMON MARKET FOR EASTERN AND SOUTHERN AFRICA (COMESA)":["2023"],"EAST AFRICAN COMMUNITY (EAC)":["2023","2025"],"ECONOMIC COMMUNITY OF WEST AFRICAN STATES (ECOWAS)":["2023","2025"],"EUROSTAT, EUROPEAN COMMISSION (EUROSTAT)":["2023","2024"],"INTER-AMERICAN DEVELOPMENT BANK (IDB)":["2025"],"INTERGOVERNMENTAL AUTHORITY ON DEVELOPMENT (IGAD)":["2023"],"INTERNAL DISPLACEMENT MONITORING CENTRE (IDMC)":["2024","2025"],"INTERNATIONAL DATA ALLIANCE FOR CHILDREN ON THE MOVE (IDAC)":["2023"],"INTERNATIONAL ORGANIZATION FOR MIGRATION (IOM)":["2024","2025"],"JOINT IDP PROFILING SERVICES (JIPS)":["2024","2025"],"ORGANISATION FOR ECONOMIC CO-OPERATION AND DEVELOPMENT (OECD)":["2023"],"SCALABRINI INTERNATIONAL MIGRATION NETWORK":["2024","2025"],"STATISTICAL, ECONOMIC AND SOCIAL RESEARCH AND TRAINING CENTRE FOR ISLAMIC COUNTRIES (SESRIC)":["2024","2025"],"STATISTICS SWEDEN AT STATAFRIC":["2023"],"UNITED NATIONS CHILDREN’S FUND (UNICEF)":["2023"],"UNITED NATIONS DEVELOPMENT PROGRAMME (UNDP)":["2025"],"UNITED NATIONS ECONOMIC AND SOCIAL COMMISSION FOR ASIA AND THE PACIFIC (UN-ESCAP)":["2023","2024"],"UNITED NATIONS ECONOMIC AND SOCIAL COMMISSION FOR WESTERN ASIA (UN-ESCWA)":["2023"],"UNITED NATIONS ECONOMIC COMMISSION FOR EUROPE (UNECE)":["2024","2025"],"UNITED NATIONS EDUCATIONAL, SCIENTIFIC AND CULTURAL ORGANIZATION (UNESCO)":["2023"],"UNITED NATIONS HIGH COMMISSIONER FOR REFUGEES (UNHCR)":["2023","2024","2025"],"UNITED NATIONS POPULATION FUND (UNFPA)":["2025"],"UNITED NATIONS RELIEF AND WORKS AGENCY FOR PALESTINE REFUGEES IN THE NEAR EAST (UNRWA)":["2024","2025"],"UNITED NATIONS STATISTICAL INSTITUTE FOR ASIA AND THE PACIFIC (UNSIAP)":["2023","2024"],"US CENSUS BUREAU":["2023"],"WORLD BANK (WB)":["2024","2025"],"WORLD BANK-UNHCR JOINT DATA CENTER ON FORCED DISPLACEMENT (JDC)":["2024","2025"],"WORLD HEALTH ORGANIZATION (WHO)":["2025"]}};
  var REGION_GROUPS = {"Asia and Oceania":["Afghanistan","Australia","Bangladesh","Bhutan","Brunei","Cambodia","China","India","Indonesia","Japan","Kazakhstan","Kiribati","Kyrgyzstan","Laos","Malaysia","Marshall Islands","Mongolia","Myanmar","Nauru","Nepal","New Caledonia","New Zealand","North Korea","Pakistan","Papua New Guinea","Philippines","Singapore","Solomon Is.","South Korea","Taiwan","Tajikistan","Thailand","Timor-Leste","Tuvalu","Uzbekistan","Vanuatu","Vietnam","Sri Lanka","Maldives"],"Europe":["Albania","Andorra","Austria","Belarus","Belgium","Bosnia and Herz.","Bulgaria","Croatia","Czechia","Denmark","Estonia","Finland","France","Georgia","Germany","Greece","Hungary","Iceland","Ireland","Italy","Kosovo","Latvia","Liechtenstein","Lithuania","Luxembourg","Macedonia","Moldova","Monaco","Montenegro","Netherlands","Norway","Poland","Portugal","Romania","Russia","San Marino","Serbia","Slovakia","Slovenia","Spain","Sweden","Switzerland","Ukraine","United Kingdom"],"Africa":["Algeria","Angola","Benin","Botswana","Burkina Faso","Burundi","Cabo Verde","Cameroon","Central African Rep.","Chad","Comoros","Congo","Côte d'Ivoire","Dem. Rep. Congo","Djibouti","Egypt","Eq. Guinea","Eritrea","Ethiopia","Fiji","Gabon","Gambia","Ghana","Guinea","Guinea-Bissau","Kenya","Lesotho","Liberia","Libya","Madagascar","Malawi","Mali","Malta","Mauritania","Morocco","Mozambique","Namibia","Niger","Nigeria","Rwanda","S. Sudan","Senegal","Sierra Leone","Somalia","Somaliland","South Africa","Sudan","Tanzania","Togo","Tunisia","Uganda","W. Sahara","Zambia","Zimbabwe","eSwatini","Mauritius","Seychelles"],"Americas":["Argentina","Bahamas","Barbados","Belize","Bolivia","Brazil","Canada","Chile","Colombia","Costa Rica","Cuba","Dominican Rep.","Ecuador","El Salvador","Falkland Is.","Greenland","Guatemala","Guyana","Haiti","Honduras","Jamaica","Mexico","Nicaragua","Panama","Paraguay","Peru","Puerto Rico","Samoa","Suriname","Tonga","Trinidad and Tobago","United States of America","Uruguay","Venezuela"],"Middle East":["Armenia","Azerbaijan","Bahrain","Cyprus","Iran","Iraq","Israel","Jordan","Kuwait","Lebanon","N. Cyprus","Oman","Palestine","Qatar","Saudi Arabia","Syria","Turkey","Turkmenistan","United Arab Emirates","Yemen"]};

  var LEAD = { C: { name: 'Country-led', v: 'var(--gd-country)' }, I: { name: 'Institution-led', v: 'var(--gd-inst)' } };
  var RECS = [
    { k: 'IRRS', name: 'IRRS alone', v: 'var(--gd-irrs)', using: true },
    { k: 'IRIS', name: 'IRIS alone', v: 'var(--gd-iris)', using: true },
    { k: 'IROSS', name: 'IROSS alone', v: 'var(--gd-iross)', using: true },
    { k: 'Mixed', name: 'Mixed use', v: 'var(--gd-mixed)', using: true },
    { k: 'Undet', name: 'Used, undetermined', v: 'var(--gd-undet)', using: true },
    { k: 'None', name: 'Not used', v: 'var(--gd-none)', using: false },
    { k: 'DK', name: 'Don’t know', v: 'var(--gd-dk)', using: false },
    { k: 'NR', name: 'Not reported', v: 'var(--gd-nr)', using: false }
  ];
  var RECBY = {}; RECS.forEach(function (r) { RECBY[r.k] = r; });
  var REC_DOCS = [
    { k: 'IRRS', name: 'International Recommendations on Refugee Statistics', year: 2018, url: 'https://egrisstats.org/recommendations/international-recommendations-on-refugee-statistics-irrs/' },
    { k: 'IRIS', name: 'International Recommendations on IDP Statistics', year: 2020, url: 'https://egrisstats.org/recommendations/international-recommendations-on-idp-statistics-iris/' },
    { k: 'IROSS', name: 'International Recommendations on Statelessness Statistics', year: 2023, url: 'https://egrisstats.org/recommendations/international-recommendations-on-statelessness-statistics-iross/' }
  ];
  var REP = {
    repeat: ['Possible repeat', 'Looks like an example already reported (GAIN 2025 or another 2026 response)'],
    update: ['Likely an update', 'Follow-up of an earlier example: a new stage or output'],
    new_round: ['New round', 'Another edition of a recurring activity']
  };
  var REGIONS = ['Africa', 'Americas', 'Asia and Oceania', 'Europe', 'Middle East', 'Regional / global', 'Other'];
  var PAST_ROUNDS = [
    { y: '2026', stroke: 'var(--gd-ink)', w: 2.4, dash: '' },
    { y: '2025', stroke: '#8a96ad', w: 1.8, dash: '' },
    { y: '2024', stroke: '#6f7b95', w: 1.5, dash: '5 3' },
    { y: '2023', stroke: '#5d6987', w: 1.5, dash: '2 3' }
  ];
  var ALIAS = {
    'Democratic Republic of the Congo': 'Dem. Rep. Congo', 'DR Congo': 'Dem. Rep. Congo', 'Central African Republic': 'Central African Rep.',
    'Republic of the Congo': 'Congo', 'South Sudan': 'S. Sudan', 'Republic of Moldova': 'Moldova', 'Rep. of Chad': 'Chad', 'Republic of Chad': 'Chad',
    'Cape Verde': 'Cabo Verde', 'State of Palestine': 'Palestine', 'Syrian Arab Republic': 'Syria', 'Turkiye': 'Turkey', 'Türkiye': 'Turkey',
    'Kosovo*': 'Kosovo', 'Bosnia and Herzegovina': 'Bosnia and Herz.', 'Dominican Republic': 'Dominican Rep.', 'Lao PDR': 'Laos',
    'Lao People\'s Democratic Republic': 'Laos', 'Iran (Islamic Republic of)': 'Iran', 'Russian Federation': 'Russia',
    'United Republic of Tanzania': 'Tanzania', 'Viet Nam': 'Vietnam', 'North Macedonia': 'Macedonia', 'Republic of Korea': 'South Korea',
    'Eswatini': 'eSwatini', 'Cote d\'Ivoire': 'Côte d\'Ivoire', 'Czech Republic': 'Czechia', 'Bolivia (Plurinational State of)': 'Bolivia',
    'Venezuela (Bolivarian Republic of)': 'Venezuela', 'USA': 'United States of America', 'United States': 'United States of America',
    'UK': 'United Kingdom', 'United Kingdom of Great Britain and Northern Ireland': 'United Kingdom', 'Equatorial Guinea': 'Eq. Guinea',
    'Solomon Islands': 'Solomon Is.', 'The Gambia': 'Gambia', 'Gambia (Republic of The)': 'Gambia', 'South Sudan (Republic of)': 'S. Sudan',
    'Western Sahara': 'W. Sahara', 'Timor Leste': 'Timor-Leste', 'Brunei Darussalam': 'Brunei',
    'Democratic People\'s Republic of Korea': 'North Korea', 'Netherlands (Kingdom of the)': 'Netherlands'
  };
  // countries too small for the 110m map: drawn as a dot
  var POINTS = { 'Marshall Islands': [171.2, 7.1], 'Liechtenstein': [9.55, 47.16], 'Malta': [14.4, 35.9], 'Maldives': [73.5, 4.2],
    'Tuvalu': [179.2, -8.5], 'Kiribati': [173, 1.9], 'Nauru': [166.9, -0.5], 'Samoa': [-172.1, -13.8], 'Tonga': [-175.2, -21.2],
    'Singapore': [103.8, 1.35], 'Bahrain': [50.55, 26.07], 'Comoros': [43.3, -11.7], 'Mauritius': [57.55, -20.3], 'Cabo Verde': [-23.6, 15.1],
    'Seychelles': [55.45, -4.6], 'Andorra': [1.6, 42.5], 'Monaco': [7.42, 43.74], 'San Marino': [12.45, 43.94], 'Barbados': [-59.55, 13.15] };

  var REGION_OF = {};
  Object.keys(REGION_GROUPS).forEach(function (r) { REGION_GROUPS[r].forEach(function (n) { REGION_OF[n] = r; }); });
  var MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  var WEEKDAYS = ['Sun', 'Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat'];

  // ---------------------------------------------------------------- helpers
  function esc(s) {
    return String(s == null ? '' : s).replace(/[&<>"']/g, function (c) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', '\'': '&#39;' }[c];
    });
  }
  function safeUrl(u) { return /^https:\/\//i.test(String(u || '')) ? String(u) : ''; }
  function pct(a, b) { return b ? Math.round(100 * a / b) + '%' : '–'; }
  function plural(n, one, many) { return n + ' ' + (n === 1 ? one : (many || one + 's')); }
  function num(n) { return (Math.round(n * 10) / 10).toString(); }
  function parseT(s) {
    var m = /^(\d{4})-(\d{2})-(\d{2})(?:[T ](\d{2}):(\d{2})(?::(\d{2}))?)?/.exec(String(s || '').trim());
    if (!m) return NaN;
    return Date.UTC(+m[1], +m[2] - 1, +m[3], +(m[4] || 0), +(m[5] || 0), +(m[6] || 0));
  }
  function dayFloor(t) { return Math.floor(t / DAY) * DAY; }
  function pad2(n) { return (n < 10 ? '0' : '') + n; }
  function fmtDay(t) { var d = new Date(t); return pad2(d.getUTCDate()) + ' ' + MONTHS[d.getUTCMonth()]; }
  function fmtTime(t) { var d = new Date(t); return fmtDay(t) + ' ' + pad2(d.getUTCHours()) + ':' + pad2(d.getUTCMinutes()); }
  function fmtWeekday(t) { return WEEKDAYS[new Date(t).getUTCDay()] + ' ' + fmtDay(t); }
  function splitList(s) { return String(s || '').split(/\s*[;|]\s*/).map(function (x) { return x.trim(); }).filter(Boolean); }
  function plainName(n) {
    return String(n || '').replace(/\*+$/, '').replace(/^(the\s+)?((federal|islamic|united|democratic|people.s|arab|state|kingdom|rep\.?|republic)\s+)*of\s+(the\s+)?/i, '').trim();
  }
  function mapName(c) {
    c = String(c || '').trim(); if (!c) return '';
    var a = ALIAS[c] || c;
    if (REGION_OF[a]) return a;
    var p = plainName(a); if (REGION_OF[p]) return p;
    var q = a.replace(/\*+$/, ''); if (REGION_OF[q]) return q;
    return a;
  }
  function regionOf(mn) { return !mn ? 'Regional / global' : (REGION_OF[mn] || 'Other'); }
  function shortOrg(o) { var m = String(o || '').match(/\(([A-Z][A-Za-z&\-]{1,12})\)\s*$/); return m ? m[1] : String(o || ''); }
  function lerpHex(a, b, t) {
    var pa = [1, 3, 5].map(function (i) { return parseInt(a.substr(i, 2), 16); }), pb = [1, 3, 5].map(function (i) { return parseInt(b.substr(i, 2), 16); });
    return '#' + pa.map(function (v, i) { var x = Math.round(v + (pb[i] - v) * t); return (x < 16 ? '0' : '') + x.toString(16); }).join('');
  }
  function niceMax(v) {
    if (v <= 10) return 10;
    var p = Math.pow(10, Math.floor(Math.log(v) / Math.LN10)), steps = [1, 2, 2.5, 5, 10];
    for (var i = 0; i < steps.length; i++) if (steps[i] * p >= v) return steps[i] * p;
    return 10 * p;
  }
  function ticks(max, n) { var step = niceMax(max / n), out = []; for (var v = 0; v <= max + 1e-9; v += step) out.push(v); return out; }
  function uniq(arr) { var s = {}, out = []; arr.forEach(function (x) { if (!s[x]) { s[x] = 1; out.push(x); } }); return out; }
  function countBy(arr, f) { var o = {}; arr.forEach(function (d) { var k = f(d); o[k] = (o[k] || 0) + 1; }); return o; }
  function tipAttr(text) { return ' data-tip="' + esc(text) + '"'; }

  // past respondents keyed by map name
  var PAST_C = {}; Object.keys(PAST.countries).forEach(function (n) { PAST_C[mapName(n)] = PAST.countries[n]; });
  var PAST_O = {}; Object.keys(PAST.orgs).forEach(function (n) { PAST_O[n.toUpperCase().trim()] = PAST.orgs[n]; });

  // ---------------------------------------------------------------- data
  function recOf(txt) {
    var t = String(txt || '');
    var codes = ['IRRS', 'IRIS', 'IROSS'].filter(function (k) { return new RegExp('\\b' + k + '\\b', 'i').test(t); });
    if (codes.length > 1) return { rec: 'Mixed', codes: codes };
    if (codes.length === 1) return { rec: codes[0], codes: codes };
    if (/undetermined|unspecified|not specified/i.test(t)) return { rec: 'Undet', codes: [] };
    if (/don.?t know|do not know/i.test(t)) return { rec: 'DK', codes: [] };
    if (/none of these|not used|^\s*no\s*$/i.test(t)) return { rec: 'None', codes: [] };
    return { rec: 'NR', codes: [] };
  }
  function normalise(rows) {
    if (!rows || typeof rows.length !== 'number') return [];
    var out = [];
    for (var i = 0; i < rows.length; i++) {
      var o = rows[i]; if (!o || typeof o !== 'object') continue;
      var t = parseT(o.at); if (isNaN(t)) continue;
      var country = String(o.country == null ? '' : o.country).trim(), mn = mapName(country), r = recOf(o.recs);
      var th = o.threads && typeof o.threads.length === 'number' && o.threads.length ? o.threads[0] : null;
      out.push({
        i: i, rid: String(o.rid == null ? '' : o.rid) || ('row' + i), t: t,
        kind: String(o.kind || 'example').toLowerCase() === 'response' ? 'response' : 'example',
        country: country, mn: mn, region: regionOf(mn), org: String(o.org == null ? '' : o.org).trim(),
        lead: /inst|international|org/i.test(String(o.lead || '')) ? 'I' : 'C',
        title: String(o.title == null ? '' : o.title), rec: r.rec, codes: r.codes, recTxt: String(o.recs == null ? '' : o.recs),
        src: splitList(o.src), pop: splitList(o.pops), phase: String(o.phase == null ? '' : o.phase),
        rep: String(o.rep == null ? '' : o.rep), scope: String(o.scope == null ? '' : o.scope), thread: th
      });
    }
    out.sort(function (a, b) { return a.t - b.t || a.i - b.i; });
    return out;
  }

  // ---------------------------------------------------------------- state (kept between render calls)
  var S = { lead: 'all', rec: 'all', reg: 'all', country: null, q: '', tl: 'now', span: 'win', feedKind: 'all', feedN: 100 };
  var CUR = { el: null, root: null, data: null, opts: null, rows: [], now: Date.now(), names: {} };

  function pass(d, skip) {
    skip = skip || {};
    if (!skip.lead && S.lead !== 'all' && d.lead !== S.lead) return false;
    if (!skip.rec && S.rec !== 'all' && d.kind === 'example') {
      if (S.rec === 'using') { if (!RECBY[d.rec].using) return false; }
      else if (d.rec !== S.rec) return false;
    }
    if (!skip.reg && S.reg !== 'all' && d.region !== S.reg) return false;
    if (!skip.country && S.country && d.mn !== S.country) return false;
    return true;
  }
  function examples(skip) { return CUR.rows.filter(function (d) { return d.kind === 'example' && pass(d, skip); }); }
  // every row of a questionnaire, examples or not; the Recommendations filter does not apply to responses
  function responseRows(skip) {
    var sk = {}; for (var k in (skip || {})) sk[k] = skip[k]; sk.rec = true;
    return CUR.rows.filter(function (d) { return pass(d, sk); });
  }
  function firstByRid(rows) { var seen = {}, out = []; rows.forEach(function (d) { if (!seen[d.rid]) { seen[d.rid] = 1; out.push(d); } }); return out; }
  function filtersActive() { return S.lead !== 'all' || S.rec !== 'all' || S.reg !== 'all' || !!S.country; }

  // ---------------------------------------------------------------- styles
  var CSS = [
    '.gd-root{--gd-ink:var(--ink,#14234c);--gd-ink2:var(--ink-2,#3b4868);--gd-ink3:var(--ink-3,#5f6b87);--gd-line:var(--line,#dde4ef);',
    '--gd-panel:var(--panel,#fff);--gd-panel2:var(--panel-2,#f4f8fd);--gd-teal:var(--teal,#4cc3c9);--gd-navy:var(--navy,#1c2d5a);--gd-blue:var(--blue,#3b71b9);',
    '--gd-reply:var(--reply,#b23a3b);--gd-todo:var(--todo,#c27a00);--gd-done:var(--done,#1f8a68);--gd-draft:var(--draft,#6b4fa8);',
    '--gd-country:var(--gd-blue);--gd-inst:var(--gd-teal);--gd-irrs:#8db8e3;--gd-iris:#3f78d6;--gd-iross:#e3c3a0;--gd-mixed:#9aa7bd;--gd-undet:#6b7a99;',
    '--gd-none:var(--gd-ink3);--gd-dk:#b8a3d6;--gd-nr:var(--gd-line);',
    'color:var(--gd-ink);font-family:var(--sans,system-ui,-apple-system,"Segoe UI",sans-serif);font-size:13px;line-height:1.4;min-width:0}',
    '.gd-root *{box-sizing:border-box}',
    '.gd-head{display:flex;flex-wrap:wrap;align-items:baseline;justify-content:space-between;gap:4px 16px;margin:0 0 10px}',
    '.gd-h1{font-family:var(--display,var(--sans,inherit));font-size:20px;font-weight:600;margin:0;color:var(--gd-ink)}',
    '.gd-meta{color:var(--gd-ink3);font-size:12px}',
    '.gd-mono{font-family:var(--mono,ui-monospace,Menlo,monospace)}',
    '.gd-filters{display:flex;flex-wrap:wrap;align-items:center;gap:8px 14px;background:var(--gd-panel);border:1px solid var(--gd-line);border-radius:10px;padding:8px 10px;margin-bottom:10px}',
    '.gd-fl{display:flex;align-items:center;gap:6px}',
    '.gd-lab{font-family:var(--mono,ui-monospace,Menlo,monospace);font-size:10.5px;letter-spacing:.08em;text-transform:uppercase;color:var(--gd-ink3)}',
    '.gd-seg{display:inline-flex;border:1px solid var(--gd-line);border-radius:7px;overflow:hidden}',
    '.gd-seg button{background:transparent;border:0;border-right:1px solid var(--gd-line);padding:4px 9px;font:inherit;font-size:12px;color:var(--gd-ink2);cursor:pointer}',
    '.gd-seg button:last-child{border-right:0}',
    '.gd-seg button[aria-pressed="true"]{background:var(--gd-panel2);color:var(--gd-ink);box-shadow:inset 0 -2px 0 var(--gd-blue)}',
    '.gd-root select,.gd-root input[type=search]{font:inherit;font-size:12px;color:var(--gd-ink);background:var(--gd-panel);border:1px solid var(--gd-line);border-radius:7px;padding:4px 6px;max-width:220px}',
    '.gd-btn{font:inherit;font-size:12px;color:var(--gd-ink2);background:var(--gd-panel);border:1px solid var(--gd-line);border-radius:7px;padding:4px 10px;cursor:pointer}',
    '.gd-btn:hover,.gd-seg button:hover{color:var(--gd-ink)}',
    '.gd-btn.gd-pri{color:var(--gd-blue);border-color:var(--gd-blue)}',
    '.gd-chip{display:inline-flex;align-items:center;gap:4px;background:var(--gd-panel2);border:1px solid var(--gd-line);border-radius:999px;padding:1px 4px 1px 9px;font-size:12px}',
    '.gd-chip button{background:transparent;border:0;color:var(--gd-ink3);cursor:pointer;font-size:14px;line-height:1;padding:0 4px}',
    '.gd-showing{color:var(--gd-ink3);font-size:12px;margin-left:auto}',
    '.gd-kpis{display:grid;grid-template-columns:repeat(6,minmax(0,1fr));gap:10px;margin-bottom:10px}',
    '.gd-kpi{background:var(--gd-panel);border:1px solid var(--gd-line);border-radius:10px;padding:10px 12px;min-width:0}',
    '.gd-kpi .gd-k{font-family:var(--mono,ui-monospace,Menlo,monospace);font-size:10.5px;letter-spacing:.08em;text-transform:uppercase;color:var(--gd-ink3)}',
    '.gd-kpi .gd-v{font-family:var(--display,var(--sans,inherit));font-size:26px;font-weight:600;line-height:1.15;margin-top:4px;font-variant-numeric:tabular-nums;color:var(--gd-ink)}',
    '.gd-kpi .gd-s{font-size:11.5px;color:var(--gd-ink3);margin-top:3px}',
    '.gd-bar{display:flex;height:5px;border-radius:3px;background:var(--gd-panel2);overflow:hidden;margin-top:7px}',
    '.gd-bar span{display:block;height:100%}',
    '.gd-prog{display:grid;grid-template-columns:auto 1fr auto;gap:3px 6px;align-items:center;font-size:11px;color:var(--gd-ink3);margin-top:6px}',
    '.gd-prog .gd-bar{margin:0}',
    '.gd-grid{display:grid;grid-template-columns:repeat(12,minmax(0,1fr));gap:10px}',
    '.gd-panel{background:var(--gd-panel);border:1px solid var(--gd-line);border-radius:10px;padding:12px 14px;min-width:0}',
    '.gd-s12{grid-column:span 12}.gd-s7{grid-column:span 7}.gd-s5{grid-column:span 5}.gd-s6{grid-column:span 6}.gd-s4{grid-column:span 4}',
    '.gd-ph{display:flex;flex-wrap:wrap;justify-content:space-between;align-items:flex-start;gap:6px 10px;margin-bottom:8px}',
    '.gd-h2{font-family:var(--display,var(--sans,inherit));font-size:14.5px;font-weight:600;margin:0;color:var(--gd-ink)}',
    '.gd-sub{color:var(--gd-ink3);font-size:11.5px;margin-top:2px}',
    '.gd-legend{display:flex;flex-wrap:wrap;gap:3px 12px;font-size:11.5px;color:var(--gd-ink2);margin-top:6px}',
    '.gd-sw{display:inline-block;width:10px;height:10px;border-radius:2px;margin-right:5px;vertical-align:-1px}',
    '.gd-sw.gd-ring{background:transparent!important;border-radius:50%}',
    '.gd-chart{position:relative;width:100%;min-height:40px}',
    '.gd-chart svg{display:block;overflow:visible}',
    '.gd-chart text{font-family:var(--sans,system-ui,sans-serif);font-size:10.5px;fill:var(--gd-ink3)}',
    '.gd-empty{color:var(--gd-ink3);font-size:12px;padding:14px 0;text-align:center}',
    '.gd-cty{stroke:var(--gd-panel);stroke-width:.5;cursor:default}',
    '.gd-cty.gd-has{cursor:pointer}',
    '.gd-cty.gd-has:hover{stroke:var(--gd-ink);stroke-width:1}',
    '.gd-cty.gd-sel{stroke:var(--gd-reply);stroke-width:1.6}',
    '.gd-ramp{display:flex;align-items:center;gap:6px;font-size:11px;color:var(--gd-ink3)}',
    '.gd-ramp i{display:inline-block;width:90px;height:8px;border-radius:4px}',
    '.gd-rr{display:grid;grid-template-columns:minmax(90px,140px) 1fr auto;gap:8px;align-items:center;padding:3px 4px;border-radius:6px}',
    '.gd-rr.gd-click{cursor:pointer}.gd-rr.gd-click:hover{background:var(--gd-panel2)}',
    '.gd-rr.gd-on{background:var(--gd-panel2);box-shadow:inset 3px 0 0 var(--gd-blue)}',
    '.gd-rr .gd-l{overflow:hidden;text-overflow:ellipsis;white-space:nowrap;color:var(--gd-ink2)}',
    '.gd-rr .gd-n{font-family:var(--mono,ui-monospace,Menlo,monospace);font-size:11.5px;color:var(--gd-ink);text-align:right;white-space:nowrap}',
    '.gd-rr .gd-n small{color:var(--gd-ink3);font-size:10.5px;margin-left:4px}',
    '.gd-hb{display:flex;height:12px;border-radius:3px;overflow:hidden;background:var(--gd-panel2)}',
    '.gd-hb span{display:block;height:100%}',
    '.gd-sublines{grid-column:2/4;font-family:var(--mono,ui-monospace,Menlo,monospace);font-size:10.5px;color:var(--gd-ink3);margin:-2px 0 2px}',
    '.gd-dots{display:flex;flex-wrap:wrap;gap:3px;align-items:center;min-width:0}',
    '.gd-dots i{display:block;border-radius:50%;flex:none}',
    '.gd-covers{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:8px;margin-top:10px}',
    '.gd-cover{display:block;border:1px solid var(--gd-line);border-top:3px solid var(--gd-c);border-radius:8px;padding:7px 9px;color:inherit;text-decoration:none;background:var(--gd-panel2);min-width:0}',
    '.gd-cover:hover{border-color:var(--gd-c)}',
    '.gd-cover b{font-size:12.5px;color:var(--gd-ink)}',
    '.gd-cover .gd-cv{font-family:var(--mono,ui-monospace,Menlo,monospace);font-size:18px;color:var(--gd-ink);line-height:1.2;margin-top:2px}',
    '.gd-cover .gd-cs{font-size:10.5px;color:var(--gd-ink3)}',
    '.gd-note{font-size:12px;color:var(--gd-ink2);margin:2px 0 8px}',
    '.gd-feedbar{display:flex;flex-wrap:wrap;gap:8px;align-items:center}',
    '.gd-feedbar input[type=search]{min-width:200px}',
    '.gd-tablewrap{overflow-x:auto;margin-top:8px}',
    '.gd-feed{width:100%;border-collapse:collapse;font-size:12px}',
    '.gd-feed th{text-align:left;font-family:var(--mono,ui-monospace,Menlo,monospace);font-weight:500;font-size:10.5px;letter-spacing:.06em;text-transform:uppercase;color:var(--gd-ink3);padding:5px 6px;border-bottom:1px solid var(--gd-line);white-space:nowrap}',
    '.gd-feed td{padding:6px;border-bottom:1px solid var(--gd-line);vertical-align:top;color:var(--gd-ink2)}',
    '.gd-feed td.gd-t{white-space:nowrap;font-family:var(--mono,ui-monospace,Menlo,monospace);font-size:11px}',
    '.gd-feed td.gd-ti{color:var(--gd-ink);min-width:220px}',
    '.gd-feed tr.gd-new td.gd-t{box-shadow:inset 3px 0 0 var(--gd-reply)}',
    '.gd-feed tr.gd-resp td{color:var(--gd-ink3)}',
    '.gd-tag{display:inline-flex;align-items:center;gap:4px;border:1px solid var(--gd-line);border-radius:999px;padding:0 7px;font-size:11px;white-space:nowrap;margin:1px 3px 1px 0;color:var(--gd-ink2)}',
    '.gd-tag i{display:inline-block;width:8px;height:8px;border-radius:50%}',
    '.gd-mark{display:inline-block;border-radius:999px;padding:0 7px;font-size:10.5px;font-weight:600;margin:3px 4px 0 0;border:1px solid currentColor}',
    '.gd-mark.gd-rep{color:var(--gd-todo)}.gd-mark.gd-scope{color:var(--gd-reply)}.gd-mark.gd-ph{color:var(--gd-ink3);font-weight:500}',
    '.gd-more{margin-top:8px;text-align:center}',
    '.gd-tip{position:fixed;z-index:9999;pointer-events:none;max-width:300px;background:var(--gd-panel);color:var(--gd-ink2);border:1px solid var(--gd-line);border-radius:8px;padding:7px 9px;font-size:12px;line-height:1.4;white-space:pre-line;box-shadow:0 6px 20px rgba(0,0,0,.18);opacity:0;transition:opacity .08s}',
    '.gd-tip::first-line{font-weight:600;color:var(--gd-ink)}',
    '.gd-maptools{display:flex;justify-content:space-between;align-items:center;gap:8px;flex-wrap:wrap;margin-top:6px}',
    '@media (max-width:1100px){.gd-kpis{grid-template-columns:repeat(3,minmax(0,1fr))}}',
    '@media (max-width:900px){.gd-grid{grid-template-columns:minmax(0,1fr)}.gd-s12,.gd-s7,.gd-s5,.gd-s6,.gd-s4{grid-column:auto}',
    '.gd-kpis{grid-template-columns:repeat(2,minmax(0,1fr))}.gd-covers{grid-template-columns:minmax(0,1fr)}.gd-showing{margin-left:0}}',
    '@media (max-width:420px){.gd-kpis{grid-template-columns:minmax(0,1fr)}}'
  ].join('\n');
  function injectStyle() {
    if (document.getElementById('gd-style')) return;
    var st = document.createElement('style'); st.id = 'gd-style'; st.textContent = CSS;
    (document.head || document.documentElement).appendChild(st);
  }

  // ---------------------------------------------------------------- map loading (lazy, once)
  var MAP = { status: 'idle', features: null, promise: null };
  function loadScript(src) {
    return new Promise(function (res, rej) {
      var s = document.createElement('script'); s.src = src; s.async = true;
      s.onload = function () { res(); }; s.onerror = function () { rej(new Error('Could not load ' + src)); };
      (document.head || document.documentElement).appendChild(s);
    });
  }
  function loadMap() {
    if (MAP.promise) return MAP.promise;
    MAP.status = 'loading';
    var timeout = new Promise(function (res, rej) { setTimeout(function () { rej(new Error('timeout')); }, 20000); });
    var work = Promise.resolve()
      .then(function () { return root.d3 && root.d3.geoPath && root.d3.geoNaturalEarth1 ? null : loadScript(CDN.d3); })
      .then(function () { return root.topojson && root.topojson.feature ? null : loadScript(CDN.topo); })
      .then(function () {
        if (typeof fetch !== 'function') throw new Error('no fetch');
        return fetch(CDN.world).then(function (r) { if (!r.ok) throw new Error('world ' + r.status); return r.json(); });
      })
      .then(function (topo) {
        if (!root.d3 || !root.topojson) throw new Error('libraries missing');
        MAP.features = root.topojson.feature(topo, topo.objects.countries).features.filter(function (f) { return f.properties && f.properties.name !== 'Antarctica'; });
        MAP.status = 'ready';
      });
    MAP.promise = Promise.race([work, timeout]).catch(function () { MAP.status = 'failed'; MAP.features = null; })
      .then(function () { refillMap(); });
    return MAP.promise;
  }

  // ---------------------------------------------------------------- panels: HTML skeleton
  function filterBar() {
    var rows = CUR.rows;
    var regs = REGIONS.filter(function (r) { return r === S.reg || rows.some(function (d) { return d.region === r; }); });
    var ctys = uniq(rows.filter(function (d) { return d.mn; }).map(function (d) { return d.mn; }));
    if (S.country && ctys.indexOf(S.country) < 0) ctys.push(S.country);
    ctys.sort(function (a, b) { return label(a).localeCompare(label(b)); });
    var seg = function (act, cur, opts) {
      return '<span class="gd-seg" role="group">' + opts.map(function (o) {
        return '<button type="button" data-act="' + act + '" data-v="' + esc(o[0]) + '" aria-pressed="' + (cur === o[0]) + '">' + esc(o[1]) + '</button>';
      }).join('') + '</span>';
    };
    var sel = function (act, cur, opts) {
      return '<select data-act="' + act + '" aria-label="' + esc(act) + '">' + opts.map(function (o) {
        return '<option value="' + esc(o[0]) + '"' + (o[0] === cur ? ' selected' : '') + '>' + esc(o[1]) + '</option>';
      }).join('') + '</select>';
    };
    var all = examples(), tot = CUR.rows.filter(function (d) { return d.kind === 'example'; }).length;
    return '<div class="gd-filters" role="region" aria-label="Filters">' +
      '<div class="gd-fl"><span class="gd-lab">Lead</span>' + seg('lead', S.lead, [['all', 'All'], ['C', 'Country-led'], ['I', 'Institution-led']]) + '</div>' +
      '<div class="gd-fl"><span class="gd-lab">Recommendations</span>' + sel('rec', S.rec, [['all', 'All'], ['using', 'Using any']].concat(RECS.map(function (r) { return [r.k, r.name]; }))) + '</div>' +
      '<div class="gd-fl"><span class="gd-lab">Region</span>' + sel('reg', S.reg, [['all', 'All regions']].concat(regs.map(function (r) { return [r, r]; }))) + '</div>' +
      '<div class="gd-fl"><span class="gd-lab">Country</span>' + sel('country', S.country || '', [['', 'All countries']].concat(ctys.map(function (c) { return [c, label(c)]; }))) + '</div>' +
      (S.country ? '<span class="gd-chip">' + esc(label(S.country)) + '<button type="button" data-act="country-clear" aria-label="Clear country">×</button></span>' : '') +
      (filtersActive() ? '<button type="button" class="gd-btn" data-act="reset">Reset filters</button>' : '') +
      '<span class="gd-showing">' + (filtersActive() ? 'Showing ' + all.length + ' of ' + plural(tot, 'example') : plural(tot, 'example') + ' in the feed') + '</span>' +
      '</div>';
  }
  function label(mn) { return CUR.names[mn] || mn; }

  function kpis() {
    var rows = examples(), resp = responseRows(), firsts = firstByRid(resp);
    var nResp = firsts.length;
    var withEx = {}; resp.forEach(function (d) { if (d.kind === 'example') withEx[d.rid] = 1; });
    var noEx = firsts.filter(function (d) { return !withEx[d.rid]; }).length;
    var last24 = firsts.filter(function (d) { return d.t > CUR.now - DAY; }).length;
    var ctys = uniq(rows.filter(function (d) { return d.mn; }).map(function (d) { return d.mn; }));
    var fresh = ctys.filter(function (c) { return !PAST_C[c]; }).length;
    var nC = rows.filter(function (d) { return d.lead === 'C'; }).length, nI = rows.length - nC;
    var using = rows.filter(function (d) { return RECBY[d.rec].using; }).length;
    var bar = function (parts) { return '<div class="gd-bar">' + parts.map(function (p) { return '<span style="width:' + (Math.max(0, Math.min(1, p[0])) * 100).toFixed(2) + '%;background:' + p[1] + '"></span>'; }).join('') + '</div>'; };
    var prog = function (lab, n, b, col) { return '<span>' + lab + '</span>' + bar([[n / b, col]]) + '<span class="gd-mono">' + n + '/' + b + '</span>'; };
    var tiles = [
      ['Examples', rows.length, pct(rows.length, BENCH.total) + ' of GAIN 2025 (' + BENCH.total + ')', bar([[rows.length / BENCH.total, 'var(--gd-ink2)']])],
      ['Responses', nResp, last24 + ' in the last 24 hours' + (noEx ? ' · ' + noEx + ' with no new example' : ''), ''],
      ['Countries', ctys.length, 'with at least one example' + (ctys.length ? ' · ' + fresh + ' new to GAIN since 2023' : ''), ''],
      ['Country · institution', nC + ' · ' + nI, '<i class="gd-sw" style="background:var(--gd-country)"></i>country-led · <i class="gd-sw" style="background:var(--gd-inst)"></i>institution-led',
        rows.length ? bar([[nC / rows.length, 'var(--gd-country)'], [nI / rows.length, 'var(--gd-inst)']]) : ''],
      ['Using the Recommendations', pct(using, rows.length), using + ' of ' + plural(rows.length, 'example') + ' · GAIN 2025: ' + BENCH.useC + '% / ' + BENCH.useI + '%', ''],
      ['Against GAIN 2025', pct(rows.length, BENCH.total), BENCH.total + ' examples: ' + BENCH.C + ' country-led, ' + BENCH.I + ' institution-led',
        '<div class="gd-prog">' + prog('Country', nC, BENCH.C, 'var(--gd-country)') + prog('Institution', nI, BENCH.I, 'var(--gd-inst)') + '</div>']
    ];
    return '<div class="gd-kpis">' + tiles.map(function (t) {
      return '<div class="gd-kpi"><div class="gd-k">' + t[0] + '</div><div class="gd-v">' + esc(t[1]) + '</div><div class="gd-s">' + t[2] + '</div>' + t[3] + '</div>';
    }).join('') + '</div>';
  }

  function panel(cls, key, title, sub, body, tools) {
    return '<section class="gd-panel ' + cls + '" data-panel="' + key + '"><div class="gd-ph"><div><h3 class="gd-h2">' + title + '</h3>' +
      (sub ? '<div class="gd-sub" data-sub="' + key + '">' + sub + '</div>' : '') + '</div>' + (tools || '') + '</div>' + body + '</section>';
  }
  var LEAD_LEGEND = '<div class="gd-legend"><span><i class="gd-sw" style="background:var(--gd-country)"></i>Country-led</span>' +
    '<span><i class="gd-sw" style="background:var(--gd-inst)"></i>Institution-led</span></div>';
  var DOT_LEGEND = '<div class="gd-legend"><span><i class="gd-sw" style="background:var(--gd-country);border-radius:50%"></i>Country-led</span>' +
    '<span><i class="gd-sw" style="background:var(--gd-inst);border-radius:50%"></i>Institution-led</span>' +
    '<span><i class="gd-sw gd-ring" style="box-shadow:inset 0 0 0 1.5px var(--gd-ink3)"></i>Ring: not using the Recommendations, or don’t know</span></div>';

  function skeleton() {
    var segTl = '<span class="gd-seg" role="group">' + [['now', 'This round'], ['past', 'Past rounds']].map(function (o) {
      return '<button type="button" data-act="tl" data-v="' + o[0] + '" aria-pressed="' + (S.tl === o[0]) + '">' + o[1] + '</button>';
    }).join('') + '</span>' + (S.tl === 'past' ? ' <span class="gd-seg" role="group">' + [['win', 'Collection window'], ['all', 'Whole round']].map(function (o) {
      return '<button type="button" data-act="span" data-v="' + o[0] + '" aria-pressed="' + (S.span === o[0]) + '">' + o[1] + '</button>';
    }).join('') + '</span>' : '');
    var tlBody = S.tl === 'now'
      ? '<div class="gd-chart" data-chart="timeline"></div><div class="gd-sub" style="margin:6px 0 2px">Responses per day (questionnaires, whether or not they report an example)</div><div class="gd-chart" data-chart="daily"></div>' + LEAD_LEGEND
      : '<div class="gd-chart" data-chart="past"></div><div class="gd-legend" data-legend="past"></div>';
    var tlSub = S.tl === 'now' ? 'Cumulative examples by lead, with campaign milestones and the GAIN 2025 total (' + BENCH.total + ')' : 'Responses by survey day, GAIN 2023 to 2026 (day 1 = launch; earlier test submissions count on day 1; filters not applied)';
    return '<div class="gd-grid">' +
      panel('gd-s7', 'map', 'Examples per country', 'Click a country to filter everything', '<div class="gd-chart" data-chart="map"></div><div class="gd-maptools" data-maptools></div>') +
      panel('gd-s5', 'recs', 'Use of the Recommendations', 'Click a row to filter', recsPanel()) +
      panel('gd-s12', 'timeline', 'Timeline', tlSub, tlBody, '<div>' + segTl + '</div>') +
      panel('gd-s4', 'region', 'By region', 'Each dot is an example · click a region to filter', regionPanel() + DOT_LEGEND) +
      panel('gd-s4', 'countries', 'Top countries', 'Examples per country · click to filter', countriesPanel()) +
      panel('gd-s4', 'orgs', 'Top organisations', 'Examples per organisation', orgsPanel()) +
      panel('gd-s6', 'sources', 'Data sources', 'Multi-answer: share of examples naming each', multiPanel('src')) +
      panel('gd-s6', 'pops', 'Population groups', 'Multi-answer: share of examples covering each', multiPanel('pop')) +
      panel('gd-s12', 'feed', 'Latest submissions', '', feedControls() + '<div data-feed>' + feedBody() + '</div>') +
      '</div>';
  }

  // ---------------------------------------------------------------- recommendations
  function hbar(parts, max) {
    return '<div class="gd-hb">' + parts.map(function (p) { return p[0] ? '<span style="width:' + (100 * p[0] / max).toFixed(2) + '%;background:' + p[1] + '"></span>' : ''; }).join('') + '</div>';
  }
  function recsPanel() {
    var all = examples({ rec: true }), N = all.length;
    if (!N) return '<div class="gd-empty">No examples match the filters yet.</div>';
    var using = all.filter(function (d) { return RECBY[d.rec].using; });
    var cAll = all.filter(function (d) { return d.lead === 'C'; }), iAll = all.filter(function (d) { return d.lead === 'I'; });
    var uC = using.filter(function (d) { return d.lead === 'C'; }).length, uI = using.length - uC;
    var note = '<div class="gd-note">' + using.length + ' of ' + plural(N, 'example') + ' (' + pct(using.length, N) + ') use the Recommendations. Country-led ' +
      pct(uC, cAll.length) + ', institution-led ' + pct(uI, iAll.length) + ' (GAIN 2025: ' + BENCH.useC + '% and ' + BENCH.useI + '%).</div>';
    var groups = RECS.map(function (r) {
      var v = all.filter(function (d) { return d.rec === r.k; });
      return { r: r, v: v, c: v.filter(function (d) { return d.lead === 'C'; }).length };
    }).filter(function (g) { return g.v.length || g.r.k === S.rec; });
    var max = Math.max(1, Math.max.apply(null, groups.map(function (g) { return g.v.length; })));
    var rows = groups.map(function (g) {
      var n = g.v.length, on = S.rec === g.r.k, lines = '';
      if (g.r.k === 'Mixed' && n) {
        var cmb = countBy(g.v, function (d) { return d.codes.length === 3 ? 'All three' : d.codes.join(' + '); });
        lines = '<div class="gd-sublines">' + Object.keys(cmb).sort(function (a, b) { return cmb[b] - cmb[a]; }).map(function (k) { return cmb[k] + ' ' + esc(k); }).join(' · ') + '</div>';
      }
      return '<div class="gd-rr gd-click' + (on ? ' gd-on' : '') + '" role="button" tabindex="0" data-act="rec" data-v="' + g.r.k + '"' +
        tipAttr(g.r.name + '\n' + n + ' examples (' + pct(n, N) + ')\nCountry-led ' + g.c + ' · institution-led ' + (n - g.c) + '\n' + (on ? 'Click again to clear' : 'Click to filter')) + '>' +
        '<span class="gd-l"><i class="gd-sw" style="background:' + g.r.v + '"></i>' + esc(g.r.name) + '</span>' +
        hbar([[g.c, 'var(--gd-country)'], [n - g.c, 'var(--gd-inst)']], max) +
        '<span class="gd-n">' + n + '<small>' + pct(n, N) + '</small></span></div>' + lines;
    }).join('');
    var covers = '<div class="gd-covers">' + REC_DOCS.map(function (r) {
      var app = using.filter(function (d) { return d.codes.indexOf(r.k) >= 0; }).length, alone = using.filter(function (d) { return d.rec === r.k; }).length;
      var u = safeUrl(r.url);
      return '<a class="gd-cover" style="--gd-c:' + RECBY[r.k].v + '"' + (u ? ' href="' + esc(u) + '" target="_blank" rel="noopener noreferrer"' : '') + tipAttr(r.name + ' (' + r.year + ')\nOpens the EGRISS page') + '>' +
        '<b>' + r.k + '</b> <span class="gd-cs">· ' + r.year + '</span><div class="gd-cv">' + app + '</div><div class="gd-cs">examples apply it · ' + alone + ' alone, ' + (app - alone) + ' in mixed use</div></a>';
    }).join('') + '</div>';
    return note + rows + LEAD_LEGEND + covers;
  }

  // ---------------------------------------------------------------- dot rows (region, countries, organisations)
  function exTip(d) {
    return (d.country || 'Regional / global') + ' · ' + LEAD[d.lead].name + '\n' + (d.org || 'Organisation not given') + '\n' + (d.title || 'Untitled') +
      '\n' + (d.codes.length ? d.codes.join(' + ') : RECBY[d.rec].name) + ' · submitted ' + fmtTime(d.t);
  }
  function dotRows(items, opts) {
    opts = opts || {};
    if (!items.length) return '<div class="gd-empty">No examples match the filters yet.</div>';
    var maxN = Math.max.apply(null, items.map(function (it) { return it.rows.length; }));
    var size = maxN > 60 ? 6 : maxN > 30 ? 8 : 10;
    return items.map(function (it) {
      var v = it.rows.slice().sort(function (a, b) { return (a.lead < b.lead ? -1 : a.lead > b.lead ? 1 : 0) || ((RECBY[a.rec].using ? 0 : 1) - (RECBY[b.rec].using ? 0 : 1)); });
      var nC = v.filter(function (d) { return d.lead === 'C'; }).length, using = v.filter(function (d) { return RECBY[d.rec].using; }).length;
      var on = opts.isOn && opts.isOn(it);
      var tip = it.label + '\nCountry-led ' + nC + ' · institution-led ' + (v.length - nC) + '\nUsing the Recommendations ' + pct(using, v.length) + (it.note ? '\n' + it.note : '') +
        (opts.act ? '\n' + (on ? 'Click again to clear' : 'Click to filter') : '');
      return '<div class="gd-rr' + (opts.act ? ' gd-click' : '') + (on ? ' gd-on' : '') + '"' + (opts.act ? ' role="button" tabindex="0" data-act="' + opts.act + '" data-v="' + esc(it.key) + '"' : '') + tipAttr(tip) + '>' +
        '<span class="gd-l">' + esc(it.label) + '</span><span class="gd-dots">' + v.map(function (d) {
          var c = LEAD[d.lead].v, st = 'width:' + size + 'px;height:' + size + 'px;' + (RECBY[d.rec].using ? 'background:' + c : 'box-shadow:inset 0 0 0 1.5px ' + c);
          return '<i style="' + st + '"' + tipAttr(exTip(d)) + '></i>';
        }).join('') + '</span><span class="gd-n">' + v.length + '</span></div>';
    }).join('');
  }
  function groupRows(rows, key) {
    var m = {}, order = [];
    rows.forEach(function (d) { var k = key(d); if (k == null) return; if (!m[k]) { m[k] = []; order.push(k); } m[k].push(d); });
    return order.map(function (k) { return { key: k, rows: m[k] }; }).sort(function (a, b) { return b.rows.length - a.rows.length || (a.key < b.key ? -1 : 1); });
  }
  function regionPanel() {
    var items = groupRows(examples({ reg: true }), function (d) { return d.region; }).map(function (g) {
      var nc = uniq(g.rows.filter(function (d) { return d.mn; }).map(function (d) { return d.mn; })).length;
      return { key: g.key, label: g.key, rows: g.rows, note: g.key === 'Regional / global' ? 'Examples with no single country' : plural(nc, 'country', 'countries') };
    });
    return dotRows(items, { act: 'reg', isOn: function (it) { return S.reg === it.key; } });
  }
  function countriesPanel() {
    var items = groupRows(examples({ country: true }), function (d) { return d.mn || null; }).slice(0, 10).map(function (g) {
      var past = PAST_C[g.key];
      return { key: g.key, label: label(g.key), rows: g.rows, note: plural(uniq(g.rows.map(function (d) { return d.org; })).length, 'organisation') +
        (past ? ' · reported in GAIN ' + past.join(', ') : ' · new to GAIN since 2023') };
    });
    return dotRows(items, { act: 'country', isOn: function (it) { return S.country === it.key; } });
  }
  function orgsPanel() {
    var items = groupRows(examples(), function (d) { return d.org ? d.org.toUpperCase() : 'NOT NAMED'; }).slice(0, 10).map(function (g) {
      var full = g.rows[0].org || 'Not named', past = PAST_O[g.key];
      var lab = shortOrg(full); if (lab.length > 44) lab = lab.slice(0, 42) + '…';
      return { key: g.key, label: lab, rows: g.rows, note: full + '\n' + plural(uniq(g.rows.map(function (d) { return d.country || 'Regional / global'; })).length, 'country', 'countries') + ', or regional or global' +
        (past ? ' · reported in GAIN ' + past.join(', ') : '') };
    });
    return dotRows(items);
  }
  function multiPanel(field) {
    var rows = examples(), tally = {}, order = [];
    rows.forEach(function (d) { d[field].forEach(function (s) { if (!tally[s]) { tally[s] = []; order.push(s); } tally[s].push(d); }); });
    var items = order.map(function (k) { return { k: k, v: tally[k] }; }).sort(function (a, b) { return b.v.length - a.v.length; }).slice(0, 10);
    if (!items.length) return '<div class="gd-empty">No examples match the filters yet.</div>';
    var max = items[0].v.length;
    return items.map(function (it) {
      var n = it.v.length, c = it.v.filter(function (d) { return d.lead === 'C'; }).length;
      return '<div class="gd-rr"' + tipAttr(it.k + '\n' + n + ' examples (' + pct(n, rows.length) + ' of examples)\nCountry-led ' + c + ' · institution-led ' + (n - c)) + '>' +
        '<span class="gd-l">' + esc(it.k) + '</span>' + hbar([[c, 'var(--gd-country)'], [n - c, 'var(--gd-inst)']], max) +
        '<span class="gd-n">' + n + '<small>' + pct(n, rows.length) + '</small></span></div>';
    }).join('') + LEAD_LEGEND;
  }

  // ---------------------------------------------------------------- feed
  function feedControls() {
    return '<div class="gd-feedbar"><input type="search" data-act="q" placeholder="Search country, organisation, title" aria-label="Search submissions" value="' + esc(S.q) + '">' +
      '<span class="gd-seg" role="group">' + [['all', 'All submissions'], ['example', 'Examples only']].map(function (o) {
        return '<button type="button" data-act="feedKind" data-v="' + o[0] + '" aria-pressed="' + (S.feedKind === o[0]) + '">' + o[1] + '</button>';
      }).join('') + '</span><span class="gd-sub" data-feedcount></span></div>';
  }
  var FEED_ROWS = [];
  function feedList() {
    var q = S.q.toLowerCase().trim();
    var rows = S.feedKind === 'example' ? examples() : CUR.rows.filter(function (d) { return d.kind === 'example' ? pass(d) : pass(d, { rec: true }); });
    if (q) rows = rows.filter(function (d) { return (d.country + ' ' + d.org + ' ' + d.title + ' ' + d.rid + ' ' + d.recTxt).toLowerCase().indexOf(q) >= 0; });
    return rows.slice().reverse();
  }
  function feedBody() {
    var rows = feedList(), hasOpen = !!(CUR.opts && typeof CUR.opts.openConversation === 'function');
    FEED_ROWS = rows.slice(0, S.feedN);
    if (!rows.length) return '<div class="gd-empty">No submissions match your search or filters.</div>';
    var body = FEED_ROWS.map(function (d, i) {
      var resp = d.kind === 'response', recTags = '';
      if (!resp) {
        recTags = d.codes.length ? d.codes.map(function (c) { return '<span class="gd-tag"><i style="background:' + RECBY[c].v + '"></i>' + c + '</span>'; }).join('')
          : '<span class="gd-tag"' + tipAttr(d.recTxt || 'Not reported') + '><i style="background:' + RECBY[d.rec].v + '"></i>' + esc(RECBY[d.rec].name) + '</span>';
      }
      var marks = '';
      if (d.phase) marks += '<span class="gd-mark gd-ph">' + esc(d.phase) + '</span>';
      if (REP[d.rep]) marks += '<span class="gd-mark gd-rep"' + tipAttr(REP[d.rep][1] + ' (a hint to check by hand)') + '>↺ ' + REP[d.rep][0] + '</span>';
      else if (d.rep) marks += '<span class="gd-mark gd-rep">' + esc(d.rep) + '</span>';
      if (d.scope) marks += '<span class="gd-mark gd-scope"' + tipAttr('Scope hint: ' + d.scope + '. May be an organisation’s own operational data, outside GAIN.') + '>⚑ May not be sufficient for GAIN</span>';
      var open = hasOpen && d.thread != null && d.thread !== '' ? '<button type="button" class="gd-btn gd-pri" data-act="open" data-i="' + i + '">Open</button>' : '';
      return '<tr class="' + (d.t > CUR.now - DAY ? 'gd-new' : '') + (resp ? ' gd-resp' : '') + '"><td class="gd-t"' + tipAttr('Questionnaire ' + d.rid) + '>' + fmtTime(d.t) + '</td>' +
        '<td>' + esc(d.country || (resp ? '–' : 'Regional / global')) + '</td><td>' + esc(d.org || '–') + '</td>' +
        '<td><span class="gd-tag"><i style="background:' + LEAD[d.lead].v + '"></i>' + LEAD[d.lead].name + '</span></td><td>' + recTags + '</td>' +
        '<td class="gd-ti">' + (resp ? '<i>Questionnaire with no new example</i>' : esc(d.title || 'Untitled')) + (marks ? '<div>' + marks + '</div>' : '') + '</td>' +
        (hasOpen ? '<td>' + open + '</td>' : '') + '</tr>';
    }).join('');
    return '<div class="gd-tablewrap"><table class="gd-feed"><thead><tr><th>Submitted (UTC)</th><th>Country</th><th>Organisation</th><th>Lead</th><th>Recommendations</th><th>Title</th>' +
      (hasOpen ? '<th></th>' : '') + '</tr></thead><tbody>' + body + '</tbody></table></div>' +
      (rows.length > S.feedN ? '<div class="gd-more"><button type="button" class="gd-btn" data-act="more">Show more (' + (rows.length - S.feedN) + ' more)</button></div>' : '');
  }
  function feedCount() {
    var rows = feedList(), ex = rows.filter(function (d) { return d.kind === 'example'; }).length;
    return rows.length + ' rows · ' + plural(ex, 'example') + ', ' + plural(rows.length - ex, 'questionnaire') + ' with no new example' +
      (S.q ? ' matching “' + S.q + '”' : '') + ' · newest first';
  }

  // ---------------------------------------------------------------- SVG charts (no libraries)
  function svgOpen(W, H, aria) { return '<svg xmlns="http://www.w3.org/2000/svg" width="' + W + '" height="' + H + '" viewBox="0 0 ' + W + ' ' + H + '" role="img" aria-label="' + esc(aria) + '">'; }
  function xDomain() {
    var rows = CUR.rows, first = rows.length ? rows[0].t : OPEN, last = rows.length ? rows[rows.length - 1].t : DEADLINE;
    return [dayFloor(Math.min(OPEN, first)), dayFloor(Math.max(DEADLINE, last, Math.min(CUR.now, DEADLINE + 30 * DAY))) + DAY];
  }
  function timelineSvg(W) {
    var H = 230, m = { t: 30, r: 74, b: 24, l: 34 };
    var rows = examples(), dom = xDomain();
    var x = function (t) { return m.l + (t - dom[0]) / (dom[1] - dom[0]) * (W - m.l - m.r); };
    var c = 0, ii = 0, pts = [{ t: dom[0], C: 0, I: 0 }];
    rows.forEach(function (d) { if (d.lead === 'C') c++; else ii++; pts.push({ t: d.t, C: c, I: ii }); });
    var endT = Math.max(rows.length ? rows[rows.length - 1].t : dom[0], Math.min(CUR.now, dom[1]));
    var yMax = niceMax(Math.max(BENCH.total * 1.08, c + ii + 4));
    var y = function (v) { return H - m.b - v / yMax * (H - m.t - m.b); };
    var step = function (acc) {
      var out = [[x(pts[0].t), y(acc(pts[0]))]];
      for (var k = 1; k < pts.length; k++) { out.push([x(pts[k].t), y(acc(pts[k - 1]))]); out.push([x(pts[k].t), y(acc(pts[k]))]); }
      out.push([x(endT), y(acc(pts[pts.length - 1]))]);
      return out;
    };
    var pstr = function (arr) { return arr.map(function (p, k) { return (k ? 'L' : 'M') + p[0].toFixed(1) + ',' + p[1].toFixed(1); }).join(''); };
    var topC = step(function (p) { return p.C; }), topT = step(function (p) { return p.C + p.I; });
    var areaC = pstr(topC) + 'L' + x(endT).toFixed(1) + ',' + y(0) + 'L' + x(pts[0].t).toFixed(1) + ',' + y(0) + 'Z';
    var areaI = pstr(topT) + pstr(topC.slice().reverse()).replace(/^M/, 'L') + 'Z';
    var s = svgOpen(W, H, 'Cumulative examples over time: ' + (c + ii) + ' examples');
    ticks(yMax, 5).forEach(function (v) {
      s += '<line x1="' + m.l + '" x2="' + (W - m.r) + '" y1="' + y(v) + '" y2="' + y(v) + '" style="stroke:var(--gd-line)"/>' +
        '<text x="' + (m.l - 6) + '" y="' + (y(v) + 3.5) + '" text-anchor="end">' + v + '</text>';
    });
    var nDays = Math.round((dom[1] - dom[0]) / DAY), every = Math.max(1, Math.ceil(nDays / Math.max(3, Math.floor((W - m.l - m.r) / 58))));
    for (var k = 0; k <= nDays; k += every) {
      var tx = x(dom[0] + k * DAY);
      s += '<line x1="' + tx + '" x2="' + tx + '" y1="' + (H - m.b) + '" y2="' + (H - m.b + 4) + '" style="stroke:var(--gd-line)"/><text x="' + tx + '" y="' + (H - m.b + 15) + '" text-anchor="middle">' + fmtDay(dom[0] + k * DAY) + '</text>';
    }
    MILESTONES.forEach(function (ms, k) {
      var mx = x(parseT(ms[0]) + DAY / 2), last = k === MILESTONES.length - 1;
      s += '<line x1="' + mx + '" x2="' + mx + '" y1="' + (m.t - 4) + '" y2="' + (H - m.b) + '" style="stroke:var(--gd-ink3)" stroke-opacity=".5" stroke-dasharray="2 3"/>';
      if (W > 460 || k % 2 === 0) s += '<text x="' + (last ? mx - 3 : mx + 3) + '" y="' + (m.t - 16 + (k % 2) * 11) + '" text-anchor="' + (last ? 'end' : 'start') + '">' + ms[1] + '</text>';
    });
    s += '<path d="' + areaC + '" style="fill:var(--gd-country)" fill-opacity=".9"/><path d="' + areaI + '" style="fill:var(--gd-inst)" fill-opacity=".9"/>';
    s += '<path d="' + pstr(topT) + '" fill="none" style="stroke:var(--gd-ink)" stroke-width="1.4"/>';
    s += '<line x1="' + m.l + '" x2="' + (W - m.r) + '" y1="' + y(BENCH.total) + '" y2="' + y(BENCH.total) + '" style="stroke:var(--gd-ink2)" stroke-dasharray="5 4"/>' +
      '<text x="' + (W - m.r + 5) + '" y="' + (y(BENCH.total) + 4) + '" style="fill:var(--gd-ink2)">GAIN 2025: ' + BENCH.total + '</text>';
    var tot = c + ii;
    s += '<circle cx="' + x(endT) + '" cy="' + y(tot) + '" r="4" style="fill:var(--gd-reply);stroke:var(--gd-panel)" stroke-width="2"/>' +
      '<text x="' + (x(endT) + 7) + '" y="' + (y(tot) - 6) + '" style="fill:var(--gd-ink);font-weight:600">' + tot + '</text>';
    // hover columns, one per day
    var cw = (W - m.l - m.r) / nDays, pi = 0, cc = 0, ci = 0;
    var perDay = countBy(firstByRid(responseRows()), function (d) { return dayFloor(d.t); });
    for (var dd = 0; dd < nDays; dd++) {
      var d0 = dom[0] + dd * DAY, d1 = d0 + DAY, addC = 0, addI = 0;
      while (pi < rows.length && rows[pi].t < d1) { if (rows[pi].lead === 'C') { cc++; addC++; } else { ci++; addI++; } pi++; }
      if (d0 > endT) break;
      s += '<rect x="' + (m.l + dd * cw).toFixed(1) + '" y="' + m.t + '" width="' + cw.toFixed(1) + '" height="' + (H - m.t - m.b) + '" fill="transparent"' +
        tipAttr(fmtWeekday(d0) + '\nBy the end of the day: ' + (cc + ci) + ' examples\nCountry-led ' + cc + ' · institution-led ' + ci +
          '\nThat day: +' + (addC + addI) + ' examples, ' + plural(perDay[d0] || 0, 'response')) + '/>';
    }
    return s + '</svg>';
  }
  function dailySvg(W) {
    var H = 80, m = { t: 6, r: 74, b: 18, l: 34 }, dom = xDomain(), nDays = Math.round((dom[1] - dom[0]) / DAY);
    var byDay = []; for (var k = 0; k < nDays; k++) byDay.push({ d: dom[0] + k * DAY, C: 0, I: 0 });
    firstByRid(responseRows()).forEach(function (r) { var i = Math.floor((r.t - dom[0]) / DAY); if (byDay[i]) byDay[i][r.lead]++; });
    var yMax = Math.max(4, Math.max.apply(null, byDay.map(function (b) { return b.C + b.I; })));
    var y = function (v) { return H - m.b - v / yMax * (H - m.t - m.b); };
    var cw = (W - m.l - m.r) / nDays, bw = Math.max(1.5, cw - 3);
    var s = svgOpen(W, H, 'New responses per day');
    s += '<line x1="' + m.l + '" x2="' + (W - m.r) + '" y1="' + y(0) + '" y2="' + y(0) + '" style="stroke:var(--gd-line)"/>' +
      '<line x1="' + m.l + '" x2="' + (W - m.r) + '" y1="' + y(yMax) + '" y2="' + y(yMax) + '" style="stroke:var(--gd-line)" stroke-dasharray="2 3"/>' +
      '<text x="' + (m.l - 6) + '" y="' + (y(yMax) + 3.5) + '" text-anchor="end">' + yMax + '</text><text x="' + (m.l - 6) + '" y="' + (y(0) + 3.5) + '" text-anchor="end">0</text>';
    byDay.forEach(function (b, i) {
      var bx = (m.l + i * cw + 1.5).toFixed(1);
      if (b.C) s += '<rect x="' + bx + '" width="' + bw.toFixed(1) + '" y="' + y(b.C) + '" height="' + (y(0) - y(b.C)) + '" style="fill:var(--gd-country)"/>';
      if (b.I) s += '<rect x="' + bx + '" width="' + bw.toFixed(1) + '" y="' + y(b.C + b.I) + '" height="' + (y(b.C) - y(b.C + b.I)) + '" style="fill:var(--gd-inst)"/>';
      s += '<rect x="' + (m.l + i * cw).toFixed(1) + '" width="' + cw.toFixed(1) + '" y="' + m.t + '" height="' + (H - m.t - m.b) + '" fill="transparent"' +
        tipAttr(fmtWeekday(b.d) + '\n' + plural(b.C + b.I, 'response') + '\nCountry-led ' + b.C + ' · institution-led ' + b.I) + '/>';
    });
    s += '<text x="' + (W - m.r + 5) + '" y="' + (y(0)) + '">per day</text>';
    return s + '</svg>';
  }
  function dayIdx(open, t) { return Math.max(1, Math.floor((dayFloor(t) - open) / DAY) + 1); }
  function pastSeries() {
    var winDays = dayIdx(OPEN, DEADLINE);
    var series = PAST_ROUNDS.map(function (h) {
      var daily = {}, open;
      if (h.y === '2026') {
        open = OPEN;
        firstByRid(CUR.rows).forEach(function (r) { var k = dayIdx(open, r.t); daily[k] = (daily[k] || 0) + 1; });
      } else {
        var rd = HISTORY[h.y]; if (!rd) return null; open = parseT(rd.open);
        Object.keys(rd.daily).forEach(function (d) { var k = dayIdx(open, parseT(d) + DAY / 2); daily[k] = (daily[k] || 0) + rd.daily[d]; });
      }
      var keys = Object.keys(daily).map(Number), last = keys.length ? Math.max.apply(null, keys) : 1;
      if (h.y === '2026') last = Math.max(last, Math.min(dayIdx(OPEN, CUR.now), winDays));
      var pts = [], c = 0;
      for (var k = 1; k <= last; k++) { c += daily[k] || 0; pts.push({ k: k, n: daily[k] || 0, c: c }); }
      return { h: h, pts: pts, total: c, open: open };
    }).filter(Boolean);
    return { series: series, winDays: winDays };
  }
  function pastSvg(W) {
    var ps = pastSeries(), series = ps.series, s26 = series[0];
    var maxK = S.span === 'win' ? Math.max(ps.winDays, s26 ? s26.pts.length : 0) : Math.max.apply(null, series.map(function (s) { return s.pts.length; }));
    var H = 230, m = { t: 14, r: 76, b: 24, l: 34 };
    var vis = function (s) { return s.pts.filter(function (p) { return p.k <= maxK; }); };
    var yMax = niceMax(Math.max(4, Math.max.apply(null, series.map(function (s) { var v = vis(s); return v.length ? v[v.length - 1].c : 0; }))) * 1.04);
    var x = function (k) { return m.l + (k - 1) / Math.max(1, maxK - 1) * (W - m.l - m.r); };
    var y = function (v) { return H - m.b - v / yMax * (H - m.t - m.b); };
    var s = svgOpen(W, H, 'Responses by survey day for GAIN 2023 to 2026');
    ticks(yMax, 5).forEach(function (v) {
      s += '<line x1="' + m.l + '" x2="' + (W - m.r) + '" y1="' + y(v) + '" y2="' + y(v) + '" style="stroke:var(--gd-line)"/><text x="' + (m.l - 6) + '" y="' + (y(v) + 3.5) + '" text-anchor="end">' + v + '</text>';
    });
    var every = Math.max(1, Math.ceil(maxK / Math.max(3, Math.floor((W - m.l - m.r) / 52))));
    for (var k = 1; k <= maxK; k += every) s += '<text x="' + x(k) + '" y="' + (H - m.b + 15) + '" text-anchor="middle">day ' + k + '</text>';
    if (maxK > ps.winDays) {
      var dx = x(ps.winDays);
      s += '<line x1="' + dx + '" x2="' + dx + '" y1="' + m.t + '" y2="' + (H - m.b) + '" style="stroke:var(--gd-ink3)" stroke-opacity=".5" stroke-dasharray="2 3"/><text x="' + (dx + 3) + '" y="' + (m.t + 8) + '">2026 deadline</text>';
    }
    var labs = [];
    series.slice().reverse().forEach(function (sr) {
      var v = vis(sr); if (!v.length) return;
      var d = '';
      v.forEach(function (p, i) { d += (i ? 'L' + x(p.k).toFixed(1) + ',' + y(v[i - 1].c).toFixed(1) + 'L' : 'M') + x(p.k).toFixed(1) + ',' + y(p.c).toFixed(1); });
      s += '<path d="' + d + '" fill="none" style="stroke:' + sr.h.stroke + '" stroke-width="' + sr.h.w + '"' + (sr.h.dash ? ' stroke-dasharray="' + sr.h.dash + '"' : '') + ' stroke-linejoin="round"/>';
      var p = v[v.length - 1]; labs.push({ sr: sr, p: p, y: y(p.c) });
    });
    labs.sort(function (a, b) { return a.y - b.y; });
    for (var i = 1; i < labs.length; i++) if (labs[i].y - labs[i - 1].y < 12) labs[i].y = labs[i - 1].y + 12;
    labs.forEach(function (l) {
      var is26 = l.sr.h.y === '2026';
      s += '<circle cx="' + x(l.p.k) + '" cy="' + y(l.p.c) + '" r="' + (is26 ? 4 : 3) + '" style="fill:' + l.sr.h.stroke + ';stroke:var(--gd-panel)" stroke-width="2"/>' +
        '<text x="' + (x(maxK) + 8) + '" y="' + (l.y + 3.5) + '"' + (is26 ? ' style="fill:var(--gd-ink);font-weight:600"' : '') + '>' + l.sr.h.y + ' · ' + l.p.c + '</text>';
    });
    var cw = (W - m.l - m.r) / Math.max(1, maxK - 1);
    for (var kk = 1; kk <= maxK; kk++) {
      var lines = ['Day ' + kk + ' (' + fmtDay(OPEN + (kk - 1) * DAY) + ' in 2026)'];
      series.forEach(function (sr) {
        var after = kk > sr.pts.length, p = sr.pts[Math.min(kk, sr.pts.length) - 1];
        lines.push('GAIN ' + sr.h.y + ': ' + (sr.h.y === '2026' && after ? '–' : (p ? p.c : 0) + ' (' + (after || !p ? '0' : '+' + p.n) + ' that day)'));
      });
      s += '<rect x="' + (x(kk) - cw / 2).toFixed(1) + '" y="' + m.t + '" width="' + cw.toFixed(1) + '" height="' + (H - m.t - m.b) + '" fill="transparent"' + tipAttr(lines.join('\n')) + '/>';
    }
    return s + '</svg>';
  }
  function pastLegend() {
    var ps = pastSeries(), s26 = ps.series[0], k26 = s26 ? s26.pts.length : 0;
    var cmp = ps.series.slice(1).map(function (sr) { var p = sr.pts[Math.min(k26, sr.pts.length) - 1]; return sr.h.y + ': ' + (p ? p.c : 0); });
    return ps.series.map(function (sr) {
      return '<span><svg width="18" height="8" aria-hidden="true"><line x1="0" x2="18" y1="4" y2="4" style="stroke:' + sr.h.stroke + '" stroke-width="' + sr.h.w + '"' + (sr.h.dash ? ' stroke-dasharray="' + sr.h.dash + '"' : '') + '/></svg> GAIN ' + sr.h.y +
        (sr.h.y === '2026' ? ' (so far)' : ' (final ' + sr.total + ')') + '</span>';
    }).join('') + (s26 ? '<span class="gd-sub" style="flex-basis:100%">Day ' + k26 + ' of GAIN 2026: ' + plural(s26.total, 'response') + ' · by the same day ' + cmp.join(', ') + '</span>' : '');
  }

  // ---------------------------------------------------------------- map (d3, loaded lazily)
  function mapCounts() {
    var counts = {}, byC = {};
    examples({ country: true }).forEach(function (d) { if (d.mn) { counts[d.mn] = (counts[d.mn] || 0) + 1; (byC[d.mn] = byC[d.mn] || []).push(d); } });
    return { counts: counts, rows: byC };
  }
  function countryTip(name, mc) {
    var rows = mc.rows[name] || [], lab = label(name), past = PAST_C[name];
    var resp = uniq(CUR.rows.filter(function (d) { return d.mn === name && pass(d, { country: true, rec: true }); }).map(function (d) { return d.rid; })).length;
    if (!rows.length) return lab + '\n' + (resp ? plural(resp, 'response') + ', no examples' : 'No examples yet') + (past ? '\nReported in GAIN ' + past.join(', ') : '');
    var nC = rows.filter(function (d) { return d.lead === 'C'; }).length, rc = countBy(rows, function (d) { return d.rec; });
    return lab + '\n' + plural(rows.length, 'example') + ' · ' + plural(resp, 'response') + '\nCountry-led ' + nC + ' · institution-led ' + (rows.length - nC) +
      '\n' + RECS.filter(function (r) { return rc[r.k]; }).map(function (r) { return r.name + ' ' + rc[r.k]; }).join(', ') +
      (past ? '\nReported in GAIN ' + past.join(', ') : '\nNew to GAIN since 2023') + '\n' + (S.country === name ? 'Click again to clear' : 'Click to filter');
  }
  function mapSvg(W) {
    if (MAP.status === 'failed') return '<div class="gd-empty">Map unavailable</div>';
    if (MAP.status !== 'ready') return '<div class="gd-empty" style="height:' + Math.round(W * 0.5) + 'px;display:flex;align-items:center;justify-content:center">Loading map…</div>';
    var d3 = root.d3, H = Math.round(W * 0.52), mc = mapCounts();
    var vals = Object.keys(mc.counts).map(function (k) { return mc.counts[k]; }), cmax = Math.max(1, Math.max.apply(null, vals.concat([1])));
    var color = function (n) { return lerpHex('#cfe3f5', '#1c2d5a', 0.15 + 0.85 * Math.sqrt((n - 1) / Math.max(1, cmax - 1))); };
    var proj = d3.geoNaturalEarth1().fitExtent([[4, 4], [W - 4, H - 4]], { type: 'Sphere' }), path = d3.geoPath(proj);
    var s = svgOpen(W, H, 'Map of examples per country');
    s += '<path d="' + path({ type: 'Sphere' }) + '" style="fill:var(--gd-panel2);stroke:var(--gd-line)"/>';
    var sel = '';
    MAP.features.forEach(function (f) {
      var n = f.properties.name, c = mc.counts[n], on = S.country === n, d = path(f); if (!d) return;
      var p = '<path d="' + d + '" class="gd-cty' + (c ? ' gd-has' : '') + (on ? ' gd-sel' : '') + '"' + (c || on ? ' data-act="country" data-v="' + esc(n) + '"' : '') +
        ' style="fill:' + (c ? color(c) : 'var(--gd-line)') + '"' + tipAttr(countryTip(n, mc)) + '/>';
      if (on) sel = p; else s += p;
    });
    s += sel;   // selected country on top, so its outline shows
    Object.keys(POINTS).forEach(function (n) {
      var c = mc.counts[n]; if (!c && S.country !== n) return;
      var xy = proj(POINTS[n]); if (!xy) return;
      s += '<circle cx="' + xy[0].toFixed(1) + '" cy="' + xy[1].toFixed(1) + '" r="4" class="gd-cty gd-has' + (S.country === n ? ' gd-sel' : '') + '" data-act="country" data-v="' + esc(n) + '" style="fill:' + (c ? color(c) : 'var(--gd-line)') + '"' + tipAttr(countryTip(n, mc)) + '/>';
    });
    s += '</svg>';
    return s;
  }
  function mapTools() {
    var mc = mapCounts(), vals = Object.keys(mc.counts).map(function (k) { return mc.counts[k]; }), cmax = Math.max(1, Math.max.apply(null, vals.concat([1])));
    var noC = examples().filter(function (d) { return !d.mn; }).length;
    var unknown = uniq(CUR.rows.filter(function (d) { return d.mn && !REGION_OF[d.mn]; }).map(function (d) { return d.country; }));
    var grad = [0, .25, .5, .75, 1].map(function (k) { return lerpHex('#cfe3f5', '#1c2d5a', 0.15 + 0.85 * Math.sqrt(k)); }).join(',');
    return '<span class="gd-ramp">1 <i style="background:linear-gradient(90deg,' + grad + ')"></i> ' + cmax + ' examples</span>' +
      '<span class="gd-sub">' + (noC ? plural(noC, 'regional or global example') + ' not shown on the map' : '') +
      (unknown.length ? (noC ? ' · ' : '') + 'Not on the map: ' + esc(unknown.join(', ')) : '') + '</span>';
  }

  // ---------------------------------------------------------------- drawing
  function widthOf(box, fallback) { var w = box && box.clientWidth; return Math.max(260, Math.floor(w || fallback || 640)); }
  function fillCharts() {
    var r = CUR.root; if (!r) return;
    var q = function (sel) { return r.querySelector(sel); };
    var tl = q('[data-chart="timeline"]'), dl = q('[data-chart="daily"]'), pa = q('[data-chart="past"]'), pl = q('[data-legend="past"]');
    try { if (tl) tl.innerHTML = timelineSvg(widthOf(tl)); } catch (e) { if (tl) tl.innerHTML = '<div class="gd-empty">Timeline unavailable</div>'; }
    try { if (dl) dl.innerHTML = dailySvg(widthOf(dl)); } catch (e) { if (dl) dl.innerHTML = ''; }
    try { if (pa) pa.innerHTML = pastSvg(widthOf(pa)); if (pl) pl.innerHTML = pastLegend(); } catch (e) { if (pa) pa.innerHTML = '<div class="gd-empty">Past rounds unavailable</div>'; }
    refillMap();
  }
  function refillMap() {
    var r = CUR.root; if (!r) return;
    var mb = r.querySelector('[data-chart="map"]'), mt = r.querySelector('[data-maptools]');
    try { if (mb) mb.innerHTML = mapSvg(widthOf(mb, 560)); } catch (e) { if (mb) mb.innerHTML = '<div class="gd-empty">Map unavailable</div>'; }
    try { if (mt) mt.innerHTML = mapTools(); } catch (e) { if (mt) mt.innerHTML = ''; }
  }
  function refreshFeed() {
    var r = CUR.root; if (!r) return;
    var fb = r.querySelector('[data-feed]'), fc = r.querySelector('[data-feedcount]');
    if (fb) fb.innerHTML = feedBody();
    if (fc) fc.textContent = feedCount();
  }
  function header() {
    var d = CUR.data || {}, latest = parseT(d.feed_latest), built = parseT(d.built_at);
    var left = Math.ceil((DEADLINE - CUR.now) / DAY);
    return '<div class="gd-head"><h2 class="gd-h1">GAIN 2026 submissions</h2><div class="gd-meta">Collection 3–22 November 2026' +
      (left > 0 ? ' · ' + plural(left, 'day') + ' to the deadline' : ' · deadline passed') +
      (!isNaN(latest) ? ' · latest submission ' + fmtTime(latest) + ' UTC' : '') + (!isNaN(built) ? ' · built ' + fmtTime(built) + ' UTC' : '') + '</div></div>';
  }
  function draw() {
    var el = CUR.el; if (!el) return;
    var html = '<div class="gd-root">' + header() + filterBar() + kpis() + skeleton() + '<div class="gd-tip" aria-hidden="true"></div></div>';
    el.innerHTML = html;
    CUR.root = el.firstChild && el.firstChild.nodeType === 1 ? el.firstChild : (el.querySelector ? el.querySelector('.gd-root') : null);
    if (CUR.root) bind(CUR.root);
    fillCharts();
    var fc = CUR.root && CUR.root.querySelector('[data-feedcount]'); if (fc) fc.textContent = feedCount();
    if (MAP.status === 'idle') loadMap();
  }
  function redraw(keepFocus) {
    var sel = null, r = CUR.root;
    if (keepFocus && r && document.activeElement && r.contains(document.activeElement)) sel = document.activeElement.getAttribute('data-act');
    draw();
    if (sel && CUR.root) { var f = CUR.root.querySelector('select[data-act="' + sel + '"]'); if (f) f.focus(); }
  }

  // ---------------------------------------------------------------- events (delegated on the root)
  function bind(r) {
    var tip = r.querySelector('.gd-tip');
    r.addEventListener('click', function (ev) {
      var t = ev.target && ev.target.closest ? ev.target.closest('[data-act]') : null; if (!t || !r.contains(t)) return;
      var act = t.getAttribute('data-act'), v = t.getAttribute('data-v');
      if (t.tagName === 'SELECT' || t.tagName === 'INPUT') return;
      if (act === 'lead') { S.lead = v; }
      else if (act === 'rec') { S.rec = S.rec === v ? 'all' : v; }
      else if (act === 'reg') { S.reg = S.reg === v ? 'all' : v; }
      else if (act === 'country') { S.country = S.country === v ? null : v; }
      else if (act === 'country-clear') { S.country = null; }
      else if (act === 'reset') { S.lead = 'all'; S.rec = 'all'; S.reg = 'all'; S.country = null; }
      else if (act === 'tl') { S.tl = v; }
      else if (act === 'span') { S.span = v; }
      else if (act === 'feedKind') { S.feedKind = v; S.feedN = 100; refreshFeed(); markPressed(r, 'feedKind', v); return; }
      else if (act === 'more') { S.feedN += 100; refreshFeed(); return; }
      else if (act === 'open') {
        var row = FEED_ROWS[+t.getAttribute('data-i')];
        if (row && row.thread != null && CUR.opts && typeof CUR.opts.openConversation === 'function') {
          try { CUR.opts.openConversation(row.thread); } catch (e) { /* the host's handler failed; nothing to redraw */ }
        }
        return;
      } else return;
      hideTip(tip); redraw(false);
    });
    r.addEventListener('keydown', function (ev) {
      if (ev.key !== 'Enter' && ev.key !== ' ') return;
      var t = ev.target; if (!t || !t.getAttribute || t.getAttribute('role') !== 'button' || !t.getAttribute('data-act')) return;
      ev.preventDefault(); t.click();
    });
    r.addEventListener('change', function (ev) {
      var t = ev.target, act = t && t.getAttribute && t.getAttribute('data-act'); if (!act || t.tagName !== 'SELECT') return;
      if (act === 'rec') S.rec = t.value || 'all';
      else if (act === 'reg') S.reg = t.value || 'all';
      else if (act === 'country') S.country = t.value || null;
      else return;
      redraw(true);
    });
    r.addEventListener('input', function (ev) {
      var t = ev.target; if (!t || !t.getAttribute || t.getAttribute('data-act') !== 'q') return;
      S.q = String(t.value || ''); S.feedN = 100; refreshFeed();
    });
    r.addEventListener('mouseover', function (ev) {
      var t = ev.target && ev.target.closest ? ev.target.closest('[data-tip]') : null;
      if (!t || !r.contains(t)) { hideTip(tip); return; }
      if (!tip) return;
      tip.textContent = t.getAttribute('data-tip'); tip.style.opacity = '1'; placeTip(tip, ev);
    });
    r.addEventListener('mousemove', function (ev) { if (tip && tip.style.opacity === '1') placeTip(tip, ev); });
    r.addEventListener('mouseleave', function () { hideTip(tip); });
  }
  function markPressed(r, act, v) {
    var bs = r.querySelectorAll('button[data-act="' + act + '"]');
    for (var i = 0; i < bs.length; i++) bs[i].setAttribute('aria-pressed', String(bs[i].getAttribute('data-v') === v));
  }
  function placeTip(tip, ev) {
    var vw = root.innerWidth || 1000, vh = root.innerHeight || 800, w = tip.offsetWidth, h = tip.offsetHeight;
    var x = ev.clientX + 14, y = ev.clientY + 14;
    if (x + w > vw - 8) x = Math.max(4, ev.clientX - w - 14);
    if (y + h > vh - 8) y = Math.max(4, ev.clientY - h - 14);
    tip.style.left = x + 'px'; tip.style.top = y + 'px';
  }
  function hideTip(tip) { if (tip) tip.style.opacity = '0'; }

  var resizeTimer = null, lastW = 0;
  function onResize() {
    clearTimeout(resizeTimer);
    resizeTimer = setTimeout(function () {
      if (!CUR.root || !CUR.root.isConnected) return;
      var w = CUR.root.clientWidth; if (w === lastW) return; lastW = w; fillCharts();
    }, 150);
  }

  // ---------------------------------------------------------------- public API
  var bound = false;
  function render(el, data, opts) {
    if (!el) return null;
    injectStyle();
    data = data && typeof data === 'object' ? data : {};
    CUR.el = el; CUR.data = data; CUR.opts = opts && typeof opts === 'object' ? opts : null;
    CUR.rows = normalise(Array.isArray(data.rows) ? data.rows : []);
    CUR.names = {};
    CUR.rows.forEach(function (d) { if (d.mn && !CUR.names[d.mn]) CUR.names[d.mn] = d.country; });
    var latest = parseT(data.feed_latest), lastRow = CUR.rows.length ? CUR.rows[CUR.rows.length - 1].t : NaN;
    CUR.now = Math.max(isNaN(latest) ? 0 : latest, isNaN(lastRow) ? 0 : lastRow) || Date.now();
    if (['all', 'using'].indexOf(S.rec) < 0 && !RECBY[S.rec]) S.rec = 'all';
    draw();
    if (!bound && root.addEventListener) { root.addEventListener('resize', onResize); bound = true; }
    lastW = CUR.root ? CUR.root.clientWidth : 0;
    return CUR.root;
  }
  function getState() { return { lead: S.lead, rec: S.rec, reg: S.reg, country: S.country, q: S.q }; }
  function setState(st) {
    st = st || {};
    ['lead', 'rec', 'reg', 'q'].forEach(function (k) { if (typeof st[k] === 'string') S[k] = st[k]; });
    if ('country' in st) S.country = st.country || null;
    if (CUR.el) draw();
  }

  root.GainDash = { render: render, getState: getState, setState: setState, version: '1.0.0',
    _test: { normalise: normalise, recOf: recOf, mapName: mapName, regionOf: regionOf } };
})(typeof window !== 'undefined' ? window : this);
