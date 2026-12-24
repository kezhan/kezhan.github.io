/* La réponse d'une question, retrouvée par un autre chemin que calcul.js : seulement d'après ce qui est écrit à l'écran (texte + début de la réponse).
 * On remplace, on essaie, on compte ou on dresse la liste des cas ; on ne recopie jamais la formule du jeu.
 *   juger(question) → true (juste), false (faux), null (forme inconnue : à ajouter ici). Servi aux deux verifier.js. */
'use strict';
var HAUT = '⁰¹²³⁴⁵⁶⁷⁸⁹';
function js(t) {      // l'écriture de l'école devient du JavaScript
  return t.replace(/[\s\u202f\u00a0]/g, '').replace(/[⁰¹²³⁴⁵⁶⁷⁸⁹⁻]+/g, function (e) { return '**(' + e.replace(/./g, function (c) { return c === '⁻' ? '-' : HAUT.indexOf(c); }) + ')'; })
    .replace(/(\d+)\/(\d+)/g, '($1/$2)').replace(/√(\d+)/g, 'Math.sqrt($1)').replace(/−/g, '-').replace(/×/g, '*').replace(/÷/g, '/').replace(/,(?=\d)/g, '.')
    .replace(/(\d|\))(?=x|\()/g, '$1*').replace(/^-x/, '-1*x').replace(/\*\*\*\(/g, '**(');
}
function val(expr, x) { var e = js(expr).replace(/x/g, '(' + x + ')'); if (!/^[-\d.+*/()e]+$/.test(e.replace(/Math\.sqrt/g, ''))) return NaN; try { return Function('return ' + e)(); } catch (y) { return NaN; } }
function pareil(a, b) { return Math.abs(a - b) < 1e-7; }
function nombre(s) { return parseFloat(s.replace(/[\s\u202f]/g, '').replace('−', '-').replace(',', '.')); }
function cote(t, x) { var c = t.split('='); return pareil(val(c[0], x), val(c[1], x)); }
function juger(q) {
  var t = q.texte, s = q.suite || '', b = q.bon, m, i, j, n, l, k;
  if (!isFinite(b)) return false;
  if (q.compte) return b === q.compte;
  if ((m = /^([\d\u202f]+), puis \?$/.exec(t))) return b - 1 === nombre(m[1]);
  if ((m = /^La moitié de (\d+)$/.exec(t))) return b + b === +m[1];
  if ((m = /^(Le|Les) (tiers|quart|cinquième|trois quarts|deux tiers) de (\d+)$/.exec(t))) { n = { tiers: [1, 3], quart: [1, 4], 'cinquième': [1, 5], 'trois quarts': [3, 4], 'deux tiers': [2, 3] }[m[2]]; return b * n[1] === n[0] * m[3]; }
  if ((m = /^(\d+) % de (\d+)$/.exec(t))) { for (i = 0, n = 0; i < +m[2]; i++) n += +m[1]; return pareil(b * 100, n); }      // m[1] centièmes pour chacun
  if ((m = /^(\d+) (.+) coûtent (\d+) €\.$/.exec(t))) { n = +/^\d+/.exec(s)[0]; return s === n + ' ' + m[2] + ' coûtent ' && b * m[1] === n * m[3]; }
  if ((m = /^Un prix de (\d+) € (augmente|baisse) de (\d+) %\.$/.exec(t))) return pareil(b * 100, m[1] * (m[2] === 'augmente' ? 100 + +m[3] : 100 - m[3]));
  if ((m = /^Triangle rectangle\. Côtés de l’angle droit : (\d+) cm et (\d+) cm\.$/.exec(t))) { for (i = 1; i * i < m[1] * m[1] + m[2] * m[2]; i++); return s === 'Hypoténuse = ' && b === i && i * i === m[1] * m[1] + m[2] * m[2]; }
  if ((m = /^Triangle rectangle\. Hypoténuse : (\d+) cm\. Un côté : (\d+) cm\.$/.exec(t))) { for (i = 1; i * i + m[2] * m[2] < m[1] * m[1]; i++); return s === 'Autre côté = ' && b === i && i * i + m[2] * m[2] === m[1] * m[1]; }
  if (t === 'On lance un dé à 6 faces.' && (m = /plus grand que (\d) = $/.exec(s))) return pareil(b, [1, 2, 3, 4, 5, 6].filter(function (x) { return x > +m[1]; }).length / 6);
  if ((m = /^On lance une pièce (\d) fois\.$/.exec(t))) { for (i = 0, n = 0, l = Math.pow(2, m[1]); i < l; i++) if (!/1/.test(i.toString(2))) n++; return s === 'Probabilité d’avoir ' + m[1] + ' fois pile = ' && pareil(b, n / l); }
  if ((m = /^Un sac : (\d+) boules? rouges? et (\d+) boules bleues\.( On tire, on remet, on tire encore\.)?$/.exec(t))) {
    l = []; for (i = 0; i < +m[1] + +m[2]; i++) l.push(i < m[1]);
    if (!m[3]) return s === 'Probabilité d’avoir une boule rouge = ' && pareil(b, l.filter(Boolean).length / l.length);
    n = 0; l.forEach(function (x) { l.forEach(function (y) { if (x && y) n++; }); }); return s === 'Probabilité d’avoir 2 rouges = ' && pareil(b, n / l.length / l.length);
  }
  if ((m = /^1 \+ 2 \+ 3 \+ … \+ (\d+)$/.exec(t))) { for (i = 1, n = 0; i <= +m[1]; i++) n += i; return b === n; }
  if ((m = /^(.+) ; …( \(toujours × (\d+)\))?$/.exec(t))) { l = m[1].split(' ; ').map(nombre); k = parseInt(s, 10); while (l.length < k) l.push(m[2] ? l[l.length - 1] * m[3] : 2 * l[l.length - 1] - l[l.length - 2]); for (i = 2; i < l.length; i++) if (m[2] ? l[i] * l[i - 2] !== l[i - 1] * l[i - 1] : l[i] - l[i - 1] !== l[1] - l[0]) return false; return / terme = $|e terme = $/.test(s) && l[k - 1] === b; }
  if ((m = /^f\(x\) = ax \+ b, f\((.+?)\) = (.+?) et f\((.+?)\) = (.+)$/.exec(t))) { l = m.slice(1).map(nombre); n = l[1] - b * l[0]; return s === 'a = ' && b * l[2] + n === l[3]; }
  if ((m = /^f\(x\) = (.+) et f\(x\) = (.+)$/.exec(t))) return s === 'x = ' && pareil(val(m[1], b), nombre(m[2]));
  if ((m = /^f\(x\) = (.+)$/.exec(t))) { k = /^f(′?)\((.+)\) = $/.exec(s); if (!k) return null; n = nombre(k[2]); return k[1] ? Math.abs((val(m[1], n + 1e-4) - val(m[1], n - 1e-4)) / 2e-4 - b) < 1e-4 : pareil(val(m[1], n), b); }
  if (/ⁿ$/.test(t) && s === 'n = ') { if (b !== Math.round(b) || b < 0) return false; var c = t.split(' = '), a = +/^\d+/.exec(c[1])[0]; for (i = 0, n = 1; i < b; i++) n *= a; return Math.abs(val(c[0]) / n - 1) < 1e-9; }
  if (s === 'Δ = ') { l = t.split(' = ')[0]; k = val(l, 0); i = val(l, 1); j = val(l, -1); n = (i + j) / 2 - k; j = (i - j) / 2; return pareil(b, j * j - 4 * n * k); }
  if (/^(Plus grande solution|Solution (né|posi)[a-zé]+) : x = $/.test(s)) { l = []; for (i = -60; i <= 60; i++) if (cote(t, i)) l.push(i); return l.length === 2 && b === (/^Plus/.test(s) ? Math.max(l[0], l[1]) : l.filter(function (x) { return /négative/.test(s) ? x < 0 : x > 0; })[0]); }
  if (s === 'x = ') { for (i = -200, l = []; i <= 200; i++) if (cote(t, i)) l.push(i); return l.length === 1 && l[0] === b; }
  if ((m = /^x = (−?\d+)$/.exec(t)) && / = $/.test(s)) return pareil(val(s.slice(0, -3), nombre(m[1])), b);
  if (/\?/.test(t) && /=/.test(t)) { k = t.replace(/\?/, String(b).replace('-', '−')); return /x/.test(k) ? [-3, 2, 7].every(function (x) { return cote(k, x); }) : cote(k, 0); }
  if (!s) { n = val(t, NaN); return isNaN(n) ? null : pareil(n, b); }
  return null;
}
// ce que l'enfant doit taper existe sur le clavier, tient dans la case, et vaut la bonne réponse
function tapable(q) {
  var r = String(q.rep).replace(/\u202f/g, ''), f = r.replace('−', '-').replace(',', '.').split('/');
  return r.length <= 8 && r.split('').every(function (c) { return /\d/.test(c) || q.touches.indexOf(c) >= 0; }) && pareil(f[1] ? f[0] / f[1] : +f[0], q.bon);
}
function lisible(t) { return !/[−×÷=√²³⁰-⁹⁻ⁿ()+%€′Δ…/?]/.test(t) && !/\d[a-z]|combienx|undefined|NaN| ,/.test(t.replace(/\d+e terme/g, '')); }      // aucun signe que la voix lirait mal
module.exports = { juger: juger, tapable: tapable, lisible: lisible, val: val };
