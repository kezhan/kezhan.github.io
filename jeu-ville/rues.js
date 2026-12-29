/* The real streets: which one we stand in, the plate with its name, its story, the four directions on the small map and on the large one.
 * The city is laid out on the real map: x = east, z = south, in metres. So the north of the game is the true north, and « this street goes from west to east » is true in real life too.
 *   const R = rues(o); await R.ville(id) ; R.temps(x, z, surPont) once in a while ; R.rose(g, n, lacet) on the small map ; R.plan(l, W, H, e) on the large one */
import { HISTOIRES } from './histoires-rues.js?v=1';
const { hypot, abs, atan2, PI, sin, cos, min, max, round } = Math, $ = i => document.getElementById(i), SVG = 'http://www.w3.org/2000/svg';
const propre = n => n.replace(/'/g, '’'), PONT = /^(Petit-)?Pont\b|^Passerelle/i, TECHNIQUE = /^(Accès|Entrée|Escalier|Parking|Porte|Dépose|Tunnel|Village|Aqua)\b/i;      // names that are on the map and on no plate
const SENS = ['Ici, on va d’ouest en est.', 'Ici, on va du nord-ouest au sud-est.', 'Ici, on va du nord au sud.', 'Ici, on va du nord-est au sud-ouest.'];

export function rues({ carte, bouton, fermer, tr, Son, gagner, niveau, lu, peut }) {
  let R = [], ici = null, id = '', essai = 0; const plaque = $('rue');
  function mesure(r, x, z) { let m = 1e9, a = 0; for (const p of r.l) for (let i = 2; i < p.length; i += 2) { const X = p[i - 2], Z = p[i - 1], u = p[i] - X, w = p[i + 1] - Z, n = u * u + w * w; if (!n) continue; const s = min(1, max(0, ((x - X) * u + (z - Z) * w) / n)), d = hypot(X + u * s - x, Z + w * s - z); if (d < m) { m = d; a = atan2(w, u); } } return [m, a]; }
  function pres(x, z, pont) {      // the street we are in ; the one we were in keeps its name until another is clearly nearer
    let b = null, m = 26; for (const r of R) { if (x < r.b[0] - 26 || x > r.b[2] + 26 || z < r.b[1] - 26 || z > r.b[3] + 26) continue; const d = mesure(r, x, z)[0] + (r.pont ? pont ? -12 : 14 : 0) - (r === ici ? 3 : 0); if (d < m) { m = d; b = r; } } return b;
  }
  function montrer() { plaque.hidden = !ici; if (!ici) return; $('rueNom').textContent = ici.n; plaque.dataset.histoire = !ici.h ? '' : lu(ici.cle) ? 'lue' : 'neuve'; }
  function plaqueDans(n) { const p = document.createElement('p'); p.className = 'note plaque'; p.setAttribute('translate', 'no'); p.textContent = n; $('texte').before(p); }
  const direction = r => { const p = r.p, a = atan2(p[p.length - 1] - p[1], p[p.length - 2] - p[0]); return SENS[(round(a / (PI / 4)) + 8) % 4]; };
  function raconter(r, suite) {
    const h = r.h, sens = direction(r), fin = [['Continuer', suite || fermer, true]];
    if (!h) { carte({ nom: 'La rue où je suis', texte: sens + ' Son histoire, nous ne la connaissons pas encore : à toi de la chercher !', suite: fin }); plaqueDans(r.n); return; }
    carte({ nom: 'La rue raconte', texte: h.q }); plaqueDans(r.n); let rates = 0; const boutons = h.c.map((t, i) => [t, i]); if ((essai++ + h.q.length) % 2) boutons.reverse();
    boutons.forEach(([t, i]) => { const b = bouton($('choix'), t, () => {
      if (i !== h.ok && ++rates < 2 && h.c.length > 2) { b.disabled = true; b.classList.add('faux'); Son.bruit('non'); return; }
      [...$('choix').children].forEach((k, j) => { k.disabled = true; if (boutons[j][1] === h.ok) k.classList.add('juste'); }); if (i !== h.ok) b.classList.add('faux'); Son.bruit(i === h.ok ? 'juste' : 'non');
      dire(h.d); if (i === h.ok) gagner(r.cle); montrer(); bouton($('suite'), 'Et encore ?', e => { e.currentTarget.remove(); $('choix').textContent = ''; dire(h.p + ' ' + sens); }); bouton($('suite'), 'Continuer', suite || fermer, true);
    }); });
  }
  function dire(t) { $('texte').textContent = t; $('carte').scrollTop = 0; if (niveau() < 1) Son.dire(t); }
  plaque.onclick = () => { if (ici && peut()) raconter(ici); };

  return {
    async ville(v) {
      id = v; R = []; ici = null; montrer(); let o; try { o = await (await fetch('villes/' + v + '-rues.json?v=1')).json(); } catch (e) { return; }      // without the names, the city stays the city
      if (v !== id) return; const H = {}; (HISTOIRES[v] || []).forEach(h => h.r.forEach(n => { H[n] = h; }));
      R = o.r.filter(r => !TECHNIQUE.test(r[0])).map(([nom, ...l]) => {
        const n = propre(nom), X = l.flatMap(p => p.filter((_, i) => !(i % 2))), Z = l.flatMap(p => p.filter((_, i) => i % 2)), long = p => { let s = 0; for (let i = 2; i < p.length; i += 2) s += hypot(p[i] - p[i - 2], p[i + 1] - p[i - 1]); return s; }, L = l.map(p => [long(p), p]).sort((a, b) => b[0] - a[0])[0], h = H[n], q = L[1], k = 2 * (q.length >> 2);
        return { n, l, h, cle: h ? 'rue-' + v + '-' + HISTOIRES[v].indexOf(h) : '', pont: PONT.test(n), b: [min(...X), min(...Z), max(...X), max(...Z)], long: L[0], p: q, x: (q[k] + q[max(0, k - 2)]) / 2, z: (q[k + 1] + q[max(1, k - 1)]) / 2 };
      });
    },
    temps(x, z, pont) { const r = pres(x, z, pont); if (r === ici) return; ici = r; montrer(); },
    get ici() { return ici; }, get toutes() { return R; }, raconter,
    // the four directions around the small map: they turn with it, the north in red
    rose(g, n, lacet) {
      const c = n / 2, r = c - 19; g.setTransform(1, 0, 0, 1, 0, 0); g.textAlign = 'center'; g.textBaseline = 'middle';
      ['Nord', 'Est', 'Sud', 'Ouest'].forEach((m, i) => { const a = i * PI / 2 - lacet, x = c + r * sin(a), y = c - r * cos(a); g.beginPath(); g.arc(x, y, i ? 15 : 19, 0, 7); g.fillStyle = i ? '#fff8ec' : '#d2232a'; g.fill(); g.lineWidth = 2.5; g.strokeStyle = i ? '#1d2340' : '#fff'; g.stroke(); g.fillStyle = i ? '#1d2340' : '#fff'; g.font = '800 ' + (i ? 23 : 30) + 'px "Baloo 2", sans-serif'; g.fillText(tr(m)[0], x, y + 2); });
    },
    // the large map does not turn: the north is up. The names lie along the streets ; the gold ones tell a story
    plan(l, W, H, e, apres) {
      const s = document.createElementNS(SVG, 'svg'), pris = []; s.setAttribute('width', 2 * W * e); s.setAttribute('height', 2 * H * e); s.setAttribute('class', 'rues'); s.setAttribute('translate', 'no');
      [...R].sort((a, b) => !!b.h - !!a.h || b.long - a.long).forEach(r => {
        const t = 13, w = r.n.length * t * .56, x = (r.x + W) * e, y = (r.z + H) * e; if (!r.h && r.long * e < w * .8) return; let a = mesure(r, r.x, r.z)[1]; if (a > PI / 2) a -= PI; if (a <= -PI / 2) a += PI;
        const pts = []; for (let k = -w / 2; k <= w / 2 + 1; k += 11) pts.push([x + cos(a) * k, y + sin(a) * k]); if (pts.some(q => pris.some(p => abs(p[0] - q[0]) < 13 && abs(p[1] - q[1]) < 13))) return; pris.push(...pts);
        const o = document.createElementNS(SVG, 'text'); o.setAttribute('translate', 'no'); o.textContent = r.n; o.setAttribute('transform', `translate(${x} ${y}) rotate(${a * 180 / PI})`); o.setAttribute('font-size', t); if (r.h) { o.setAttribute('class', 'conte'); o.setAttribute('role', 'button'); o.setAttribute('tabindex', '0'); o.onclick = () => { apres(); raconter(r); }; o.onkeydown = k => { if (k.key === 'Enter' || k.key === ' ') { k.preventDefault(); o.onclick(); } }; } s.appendChild(o);
      }); l.prepend(s);
    }
  };
}
