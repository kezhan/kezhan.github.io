/* The radio of the city: choose a style, and it plays while one walks or drives. Off when one arrives; it goes quiet while somebody speaks, and stops when the sound is off or the page hidden.
 * Notes, instruments and listening questions are those of jeu-grandes-musiques, loaded at the first touch only. All of it is in the public domain and played by our own synthesiser; the blues is written here, on the twelve-bar pattern. */
const D = '../jeu-grandes-musiques/', FORT = .34, BAS = .05;
export const STYLES = [
  { id: 'baroque', nom: 'Baroque', l: ['prelude', 'larmes'], dit: 'Le baroque, c’est la musique d’il y a 300 ou 400 ans. Une idée simple, que l’on brode et que l’on décore.' },
  { id: 'classique', nom: 'Classique', l: ['etoiles', 'cinquieme'], dit: 'Le classique, c’est l’époque de Mozart, il y a environ 250 ans. Des airs clairs, des phrases qui se répondent.' },
  { id: 'romantique', nom: 'Romantique', l: ['clara', 'montagne'], dit: 'Le romantique, c’est la musique d’il y a environ 150 ans. Elle raconte ce que l’on ressent : la peur, la joie, un secret.' },
  { id: 'ragtime', nom: 'Ragtime', l: ['feuille'], dit: 'Le ragtime est né en Amérique, chez des pianistes noirs, il y a environ 130 ans. Une main marche, l’autre danse à côté.' },
  { id: 'blues', nom: 'Blues', l: ['blues'], dit: 'Le blues est né dans le sud des États-Unis, chez les Noirs américains, il y a plus de 100 ans. Douze mesures, trois accords, et on recommence.' },
  { id: 'monde', nom: 'Chansons du monde', l: ['jasmin', 'cafard', 'aloha', 'lamma', 'geetham'], dit: 'Des chansons de Chine, du Mexique, de Hawaï, du monde arabe et d’Inde. Chacune a ses instruments.' },
  { id: 'tambours', nom: 'Tambours', l: ['agbadza'], dit: 'Au Ghana, au Togo et au Bénin, chacun tape un rythme différent. Ensemble, ils font danser tout le village.' }];

// twelve bars of four beats, each beat cut in three (that is the swing): C C C C, F F C C, G F C G. Notes as in moteur.js
export function blues() {
  const R = [36, 36, 36, 36, 41, 41, 36, 36, 43, 41, 36, 43], M = [[0, 4, 7, 9], [10, 9, 7, 4]], A = { 36: '52+58+64', 41: '51+57+60', 43: '53+59+62' };
  const basse = R.map((r, i) => M[i % 2].map(k => r + k + '/3').join(' ')).join(' '), piano = R.map(r => '-/5 ' + A[r] + '/1 -/5 ' + A[r] + '/1').join(' '), deux = s => s + ' ' + s;
  const q = '-/3 67/2 70/1 72/2 70/1 67/3 65/2 66/1 65/2 63/1 60/6', fin = '67/2 67/1 70/3 74/3 70/3 72/2 70/1 67/2 65/1 63/3 65/3 60/6 -/18', q2 = '72/2 75/1 72/2 75/1 72/6 70/2 72/1 70/2 67/1 65/3 67/3', rep = '-/3 72/2 75/1 72/2 70/1 67/3 70/2 67/1 65/2 63/1 60/6';
  return { id: 'blues', nom: 'Le blues de la ville', qui: 'écrit pour Curiopolis', ou: 'sur le modèle des douze mesures', quand: '', tempo: 66, mesure: 12, appuis: [0, 3, 6, 9], nuances: [[0, .62], [96, .74], [144, .66], [240, .85], [300, .6]], allures: [[0, 1], [284, 1], [300, .7]], timbre: 'clarinette', voix: [
    { id: 'air', nom: 'La clarinette', timbre: 'clarinette', vol: .8, s: q + ' -/24 ' + q + ' -/24 ' + fin + ' ' + q2 + ' -/24 ' + q2 + ' -/24 ' + fin.replace('60/6 -/18', '60/12 -/12') + ' 60/12' },
    { id: 'guitare', nom: 'La guitare', timbre: 'guitare', vol: .7, s: deux('-/24 ' + rep + ' -/24 ' + rep + ' -/36 -/3 67/3 65/3 62/3') + ' 48+52+58/12' },
    { id: 'piano', nom: 'Le piano', timbre: 'piano', vol: .42, s: deux(piano) + ' 52+58+64/12' }, { id: 'basse', nom: 'La contrebasse', timbre: 'pizz', vol: .8, s: deux(basse) + ' 36/12' }, { id: 'pas', nom: 'Les balais', timbre: 'coup', vol: .2, s: Array(24).fill('ti/3 ti/2 ti/1 ti/3 ti/2 ti/1').join(' ') }] };
}
const BLUES = { dessin: { q: 'La clarinette joue une phrase. Que fait la guitare ?', o: ['Elle lui répond', 'Elle joue la même chose en même temps', 'Elle se tait jusqu’à la fin'], dit: ['Oui : l’une appelle, l’autre répond, comme deux amis.', 'Oui : l’une appelle, l’autre répond. Les chanteurs de blues font pareil avec leur guitare.'] } };
const TIMBRES = { piano: 'le piano', flute: 'la flûte', clarinette: 'la clarinette', trompette: 'la trompette', violons: 'le violon', chant: 'une voix qui chante', oud: 'l’oud, un luth', veena: 'la vînâ, un grand luth', coup: 'des percussions', pizz: 'des cordes que l’on pince' };

export function radio(o) {
  const { $, Son, carte, bouton } = o, nom = 'La radio'; let K = null, prets = null, st = null, k = 0, m = null, enMarche = false, tVoix = 0, vol = FORT, suivant = 0, essai = 0, prepare = false;
  // the scripts of the music game, one after the other. Its sound module calls itself Son too: the city keeps its own
  function charger() { return prets = prets || ['partitions.js', 'moteur.js', 'morceaux.js', 'textes.js', 'son.js?v=2'].reduce((p, f) => p.then(() => new Promise((oui, non) => { const s = document.createElement('script'), a = window.Son; s.onload = () => { if (/^son/.test(f)) { K = window.Son; window.Son = a; } oui(); }; s.onerror = non; s.src = D + f; document.head.append(s); })), Promise.resolve()).then(() => new Promise(f => window.Langues && window.Langues.active && window.Langues.avec ? window.Langues.avec(['jeu-grandes-musiques'], f) : f())).then(() => { K.auDepart = () => { suivant = 0; }; }).catch(e => { prets = null; throw e; }); }
  const un = id => id === 'blues' ? (un.b = un.b || blues()) : window.Morceaux.un(id), textes = id => id === 'blues' ? BLUES : window.TextesMusiques.T[id];
  function lancer() { suivant = 0; const q = m, P = window.Moteur.lire(q); K.muet = !!Son.muet; K.volume(vol = FORT); K.stop(); const n = ++essai; prepare = true; marque(); K.preparer(P, () => { if (n !== essai || !enMarche) return; prepare = false; K.joue(P, q, { fini: () => { if (enMarche && n === essai) { k++; suivant = 1.6; } } }); }); }      // the notes are worked out first, a few at a time, so that the city does not stutter
  function marque() { const b = $('musique'); b.setAttribute('aria-pressed', String(enMarche)); b.setAttribute('aria-label', enMarche ? 'La radio, allumée' : 'La radio'); }
  async function mettre(s, i = 0) { st = s; k = i; try { await charger(); } catch (e) { return o.dire('La radio n’arrive pas. Il faut du réseau la première fois.', 4500); } m = un(s.l[k % s.l.length]); enMarche = true; o.M.radio = s.id; o.garder(); lancer(); fiche(); }
  function couper() { enMarche = false; prepare = false; suivant = 0; if (K) K.stop(); marque(); }
  function fiche() {
    const seul = st.l.length < 2, fait = o.M.faits['radio-' + m.id + '-' + (o.niveau() ? 1 : 0)];
    carte({ nom: m.nom, texte: st.dit, suite: [['Je continue ma balade', o.fermer], [fait ? 'Encore une question d’oreille' : 'Une question d’oreille', oreille, true], ...(seul ? [] : [['Un autre morceau', () => mettre(st, k + 1), true]]), ['Un autre style', menu, true], ['Éteindre la radio', () => { couper(); o.fermer(); }, true]] });
    const p = document.createElement('p'); p.className = 'note joue'; [m.qui, m.ou, m.quand].filter(Boolean).forEach(t => { const x = document.createElement('span'); x.textContent = t; p.append(x); }); $('texte').before(p);
    if (Son.muet) { const q = document.createElement('p'); q.className = 'note'; q.textContent = 'Le son est coupé : touche le haut-parleur, en haut, pour entendre.'; $('texte').after(q); }
  }
  // little ones: which instrument is it? The others: how does the tune move? (the questions of the music game)
  function oreille() {
    const n = o.niveau(), air = m.voix[0].timbre; let q, l, r;
    if (!n) { q = 'Écoute bien. Qu’est-ce que tu entends ?'; const a = ['piano', 'trompette', 'flute', 'violons', 'coup', 'chant', 'clarinette'].filter(t => t !== air && !m.voix.some(v => v.timbre === t || t === 'violons' && /^(altos|violoncelles)$/.test(v.timbre) || t === 'chant' && v.timbre === 'choeur')).sort(() => Math.random() - .5); l = [air, ...a.slice(0, 2)].map(t => TIMBRES[t] || t); r = 'Oui, bien écouté ! Ici, un ordinateur imite l’instrument.'; }
    else { const t = textes(m.id).dessin; q = t.q; l = t.o; r = t.dit[1]; }
    let faux = 0; if (enMarche && !prepare && !K.vif()) lancer(); carte({ nom: m.nom, texte: q }); const av = n && textes(m.id).avant; if (av) { const p = document.createElement('p'); p.className = 'note joue'; p.textContent = av[0]; $('texte').before(p); }
    l.map((c, i) => [Math.random(), c, i]).sort((a, b) => a[0] - b[0]).forEach(([, c, i]) => { const b = bouton($('choix'), c, () => { if (i && !faux++) { b.disabled = true; b.classList.add('faux'); Son.bruit('non'); return; } [...$('choix').children].forEach((x, j) => { x.disabled = true; }); b.classList.add(i ? 'faux' : 'juste'); Son.bruit(i ? 'non' : 'juste'); $('texte').textContent = i ? 'C’était : ' + o.tr(l[0]) + '.' : r; if (o.age() < 9) Son.dire($('texte').textContent); if (!i && !faux) o.gagner('radio-' + m.id + '-' + (n ? 1 : 0), n); bouton($('suite'), 'Continuer', fiche); $('carte').scrollTop = 0; }); });
  }
  // what listening costs in real life: a small sum, every month
  function prix() {
    const n = o.niveau(), t = n < 2 ? ['Dans la vraie vie, écouter toute la musique que l’on veut se paie chaque mois. Si cela coûte 10 curios par mois, combien pour une année ?', ['10 curios', '100 curios', '120 curios'], 2, 'Une année a 12 mois : 12 × 10 = 120. Une petite somme, chaque mois, finit par en faire une grande.']
      : ['Dans la vraie vie, écouter toute la musique que l’on veut se paie chaque mois. Seul : 11 curios par mois. En famille : 18 curios par mois, pour six personnes. Vous êtes quatre. Combien gagne-t-on en un an à le prendre ensemble ?', ['84 curios', '312 curios', '528 curios'], 1, 'Chacun de son côté : 4 × 11 × 12 = 528. Ensemble : 18 × 12 = 216. Et 528 − 216 = 312. Une petite somme de chaque mois se compte toujours sur l’année.'];
    let faux = 0; carte({ nom, texte: t[0] }); t[1].forEach((c, i) => { const b = bouton($('choix'), c, () => { if (i !== t[2] && !faux++) { b.disabled = true; b.classList.add('faux'); return Son.bruit('non'); } [...$('choix').children].forEach((x, j) => { x.disabled = true; if (j === t[2]) x.classList.add('juste'); }); Son.bruit(i === t[2] ? 'juste' : 'non'); $('texte').textContent = t[3]; if (o.age() < 9) Son.dire(t[3]); if (i === t[2] && !faux) o.gagner('radio-prix-' + min2(n), n); bouton($('suite'), 'Continuer', menu); $('carte').scrollTop = 0; }); });
  }
  const min2 = n => n > 1 ? 2 : 1;
  function menu() {
    carte({ nom, texte: 'Choisis ta musique. Elle t’accompagne à pied comme en voiture.', classe: 'jours', suite: [...(enMarche ? [['Éteindre la radio', () => { couper(); o.fermer(); }, true]] : []), ...(o.niveau() ? [['Combien ça coûte, en vrai ?', prix, true]] : [])] });
    STYLES.forEach(s => { const b = bouton($('choix'), s.nom, () => mettre(s)); if (enMarche && s === st) b.setAttribute('aria-pressed', 'true'); });
  }
  $('musique').onclick = () => { if (enMarche) fiche(); else menu(); };
  return {
    menu, couper, mettre: (id, i) => mettre(STYLES.find(s => s.id === id), i), get etat() { return { enMarche, style: st && st.id, morceau: m && m.id, vif: !!K && K.vif(), vol, muet: !!K && K.muet }; }, get son() { return K; },
    // called at each image: quiet while a voice speaks, silent when the sound is off, and the next piece after a breath
    pas(dt) {
      if (!enMarche || !K) return; if (K.muet !== !!Son.muet) { K.couper(!!Son.muet); if (!Son.muet) K.volume(vol); }
      if ((tVoix -= dt) < 0) { tVoix = .2; let parle = false; try { parle = window.speechSynthesis.speaking; } catch (e) { /* no voice */ } const v = parle ? BAS : FORT; if (v !== vol) K.volume(vol = v); }
      if (suivant > 0) { if ((suivant -= dt) <= 0) { m = un(st.l[k % st.l.length]); lancer(); } } else if (!prepare && !K.vif()) suivant = .8;
    }
  };
}
