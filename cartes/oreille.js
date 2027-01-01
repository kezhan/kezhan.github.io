// Le combat de l'enfant qui ne lit pas encore : tout s'entend et se montre, sur les images de ses propres cartes.
//   Oreille.poser(panneau, genre)   // genre : 'ecoute' (où est le volcan ?), 'devine' (une devinette), 'compte', 'son' (ça commence comme…) ; rend { juste, titre }
// Le niveau de chaque épreuve suit l'enfant (album.oreille) : une réussite le monte un peu, une erreur le baisse un peu. Plus haut : plus d'images, des nombres plus grands, deux ou trois cartes à retenir dans l'ordre.
window.Oreille = (function () {
  'use strict';
  const A = window.Album;
  // toujours l'image de base (la loupe reste une loupe, même si la carte a évolué) ; carte : [comment on la dit, son premier son, un mot qui commence pareil, sa devinette]
  const MOTS = {
    'baleine-bleue': ['la baleine', 'b', 'bateau', 'Je vis dans la mer. Je suis le plus gros animal du monde.'],
    't-rex': ['le tyrannosaure', 't', 'tigre', 'Je suis un dinosaure. J’ai d’énormes dents.'],
    volcan: ['le volcan', 'v', 'vélo', 'Je suis une montagne. Quand je me réveille, je crache du feu.'],
    soleil: ['le Soleil', 's', 'soldat', 'Je brille dans le ciel. Quand je me couche, il fait nuit.'],
    orage: ['l’orage', 'o', 'orange', 'Dans le ciel, je fais du bruit et des éclairs.'],
    squelette: ['le squelette', 's', 'ski', 'Je suis dans ton corps. Je suis tous tes os.'],
    faucon: ['le faucon', 'f', 'fauteuil', 'Je suis un oiseau. Je plonge plus vite que tous les autres.'],
    renne: ['le renne', 'r', 'règle', 'Je marche dans la neige, avec de grands bois sur la tête.'],
    guepard: ['le guépard', 'g', '', 'J’ai des taches. Personne ne court plus vite que moi.'],
    salamandre: ['la salamandre', 's', 'salade', 'Je suis noire et jaune. Je vis dans la forêt mouillée.'],
    'pop-corn': ['le pop-corn', 'p', 'pomme', 'Je suis un grain de maïs. Quand j’ai chaud, je saute !'],
    pieuvre: ['la pieuvre', 'p', 'pied', 'Je vis dans la mer, et j’ai huit bras.'],
    araignee: ['l’araignée', 'a', 'arrosoir', 'J’ai huit pattes, et je tisse une toile.'],
    cameleon: ['le caméléon', 'k', 'camion', 'Je change de couleur. J’attrape les insectes avec ma très longue langue.'],
    ninja: ['le ninja', 'n', 'nid', 'Tout en noir, je marche sur les toits sans faire de bruit.'],
    flocon: ['le flocon', 'f', 'fleur', 'Je tombe du ciel en hiver. Dans ta main, je fonds.'],
    tartine: ['la tartine', 't', 'tarte', 'Je suis une tranche de pain. Je sors du grille-pain, toute chaude.'],
    'chauve-souris': ['la chauve-souris', 'ch', 'chaussette', 'Je vole la nuit. Je dors la tête en bas.'],
    oignon: ['l’oignon', 'o', '', 'Je suis un légume. Quand on me coupe, on pleure.'],
    taupe: ['la taupe', 't', '', 'Je creuse des tunnels sous la terre.'],
    scarabee: ['le scarabée', 's', '', 'Je suis un insecte. J’ai une grande corne et une carapace.'],
    colibri: ['le colibri', 'k', 'collier', 'Je suis un tout petit oiseau. Je bois le jus sucré des fleurs.'],
    axolotl: ['l’axolotl', 'a', '', 'Je vis dans l’eau. Je suis rose, avec des plumets autour de la tête.'],
    dionee: ['la plante carnivore', 'p', 'plage', 'Je suis une plante, et j’attrape des mouches !'],
    dauphin: ['le dauphin', 'd', '', 'Je vis dans la mer, et je fais de grands sauts hors de l’eau.'],
    narval: ['le narval', 'n', 'narine', 'Je nage sous la glace, avec une très longue dent, comme une corne.'],
    sapin: ['le sapin', 's', 'sac', 'Je suis un arbre toujours vert. On me décore à Noël.'],
    'arc-en-ciel': ['l’arc-en-ciel', 'a', 'arbre', 'J’ai plein de couleurs. J’arrive avec la pluie et le soleil.'],
    pharaon: ['le pharaon', 'f', 'farine', 'Il y a très longtemps, j’étais le roi de l’Égypte.'],
    tardigrade: ['le tardigrade', 't', 'tasse', 'Je suis si petit qu’il faut un microscope pour me voir.'],
    komodo: ['le dragon de Komodo', 'd', '', 'Je suis le plus gros lézard du monde.'],
    aimant: ['l’aimant', 'e', '', 'J’attire les trombones et tout ce qui est en fer.'],
    boussole: ['la boussole', 'b', 'bouche', 'J’ai une aiguille. Elle montre toujours le nord.'],
    loupe: ['la loupe', 'l', 'loup', 'Quand tu regardes à travers moi, tout devient plus grand.'],
    'grenouille-verre': ['la grenouille', 'g', '', 'Je suis verte, et je saute.'],
    cerveau: ['le cerveau', 's', 'cerf', 'Je suis dans ta tête. C’est avec moi que tu réfléchis.'],
    levure: ['le pain', 'p', '', 'Le boulanger me pétrit, puis me met au four.'],
    hexagone: ['l’abeille', 'a', '', 'Je vole de fleur en fleur, et je fais du miel.']
  };
  // les sons changent avec la langue : [premier son, un mot qui commence pareil], dans chaque langue où le combat est traduit (joueurs/textes/)
  const AILLEURS = { en: {
    'baleine-bleue': ['w', 'window'], 't-rex': ['t', 'tiger'], volcan: ['v', 'van'], soleil: ['s', 'sock'], orage: ['s', 'stone'], squelette: ['s', 'ski'], faucon: ['f', 'fork'], renne: ['r', 'rabbit'], guepard: ['ch', 'cheese'], salamandre: ['s', 'sandwich'],
    'pop-corn': ['p', 'pot'], pieuvre: ['o', 'orange'], araignee: ['s', 'spoon'], cameleon: ['k', 'cat'], ninja: ['n', 'nest'], flocon: ['s', 'snail'], tartine: ['t', 'toad'], 'chauve-souris': ['b', 'bag'], oignon: ['u', 'umbrella'], taupe: ['m', 'mouse'],
    scarabee: ['b', 'bean'], colibri: ['h', 'hat'], axolotl: ['a', 'apple'], dionee: ['f', 'flower'], dauphin: ['d', 'dog'], narval: ['n', 'nose'], sapin: ['f', 'finger'], 'arc-en-ciel': ['r', 'rocket'], pharaon: ['f', 'fairy'], tardigrade: ['t', 'table'],
    komodo: ['k', 'coat'], aimant: ['m', 'map'], boussole: ['k', 'cup'], loupe: ['m', 'mat'], 'grenouille-verre': ['f', 'friend'], cerveau: ['b', 'bread'], levure: ['b', 'brush'], hexagone: ['b', 'beach']
  } };
  const langue = () => window.Langues && Langues.active ? Langues.langue : 'fr', son = id => langue() === 'fr' ? MOTS[id].slice(1, 3) : (AILLEURS[langue()] || {})[id] || ['', ''];
  // ces cartes se ressemblent trop pour une devinette ou une oreille débutante : jamais ensemble
  const PROCHES = [['baleine-bleue', 'narval', 'dauphin'], ['tartine', 'levure'], ['colibri', 'hexagone'], ['tardigrade', 'axolotl'], ['salamandre', 'komodo', 'cameleon']];
  const GENRES = {
    ecoute: ['Écoute', 'Reconnaître à l’oreille', '<path d="M17 38c-6 0-8-4-8-9 0-5-4-6-4-13C5 8 11 3 19 3s14 6 14 13c0 8-7 9-8 14-1 5-3 8-8 8z"/><path d="M12 17c0-5 3-8 7-8s7 3 7 7-5 5-6 9" /><path d="M38 9c4 5 4 12 0 17M43 4c7 8 7 20 0 28"/>'],
    devine: ['Devine', 'Résoudre une devinette', '<path d="M13 15c0-7 5-11 11-11s11 4 11 10c0 8-11 8-11 17"/><circle cx="24" cy="39" r="1.6"/>'],
    compte: ['Compte', 'Compter', '<rect x="5" y="4" width="38" height="36" rx="8"/><circle cx="15" cy="13" r="2.4"/><circle cx="33" cy="13" r="2.4"/><circle cx="24" cy="22" r="2.4"/><circle cx="15" cy="31" r="2.4"/><circle cx="33" cy="31" r="2.4"/>'],
    son: ['Les sons', 'Entendre le premier son', '<path d="M4 22C10 10 18 7 24 12c6-5 14-2 20 10-6 14-34 14-40 0z"/><path d="M4 22c12 3 28 3 40 0"/>']
  };
  const dessin = g => '<svg viewBox="0 0 48 44" aria-hidden="true">' + GENRES[g][2] + '</svg>';
  const majuscule = t => t.charAt(0).toUpperCase() + t.slice(1), melange = A.melange, hasard = A.hasard, attendre = ms => new Promise(ok => setTimeout(ok, ms));
  const src = id => 'images/' + id + '.webp', proches = (a, b) => PROCHES.some(l => l.includes(a) && l.includes(b));

  function niveau(g) { const o = A.lire().oreille || {}, j = Joueurs.courant(); return typeof o[g] === 'number' ? o[g] : borne((j ? +j.age : 4) - 2.6); }
  const borne = n => Math.max(1, Math.min(6, n));
  function suivre(g, juste) { const n = borne(niveau(g) + (juste ? 0.3 : -0.4)), a = A.lire(); if (!a.oreille || typeof a.oreille !== 'object') a.oreille = {}; a.oreille[g] = Math.round(n * 10) / 10; A.ecrire(a); }
  const genres = () => Object.keys(GENRES).filter(g => g !== 'son' || langue() === 'fr' || AILLEURS[langue()]);

  let vues = [];
  // la cible vient de l'album, et pas deux fois de suite ; les autres images aussi, puis du reste des cartes
  function tirer(bon) {
    const miennes = A.lire().cartes, l = Object.keys(MOTS).filter(id => A.parId[id] && bon(id)), neuves = l.filter(id => !vues.includes(id)), a = neuves.filter(id => miennes[id]), choix = a.length ? a : neuves.length ? neuves : l;
    const id = choix[hasard(choix.length)]; vues.push(id); if (vues.length > 6) vues.shift(); return id;
  }
  function autour(id, combien, bon) {
    const miennes = A.lire().cartes, l = melange(Object.keys(MOTS).filter(x => x !== id && A.parId[x] && bon(x))), r = []; l.sort((x, y) => (miennes[y] ? 1 : 0) - (miennes[x] ? 1 : 0));
    l.forEach(x => { if (r.length < combien && !proches(x, id)) r.push(x); }); return r;
  }
  function question(g) {
    const n = niveau(g), images = n < 1.4 ? 2 : n < 2.4 ? 3 : 4;
    if (g === 'compte') {
      const id = tirer(() => true), max = n < 1.5 ? 3 : n < 2.5 ? 5 : n < 3.5 ? 7 : 10, deux = n >= 4.4, a = deux ? 2 + hasard(4) : 1 + hasard(max), b = deux ? 1 + hasard(4) : 0, t = a + b, f = [t - 1, t + 1, t + 2, t - 2].filter(x => x > 0).slice(0, images - 1);
      return { dit: deux ? a + ' et encore ' + b + '. Combien en tout ?' : 'Combien y en a-t-il ?', montre: id, groupes: deux ? [a, b] : [a], choix: [t].concat(f).sort((x, y) => x - y), ordre: [t], bien: 'Oui, ' + t + ' !', non: 'Compte avec moi : ' + Array.from({ length: t }, (_, i) => i + 1).join(', ') + '.' };
    }
    if (g === 'son') {
      const id = tirer(x => son(x)[1]), m = son(id), v = [m[0]], f = []; autour(id, 30, x => son(x)[0] !== m[0]).forEach(x => { if (f.length < images - 1 && !v.includes(son(x)[0])) { v.push(son(x)[0]); f.push(x); } });
      return { dit: 'Quelle image commence comme « ' + m[1] + ' » ?', noms: true, choix: melange([id].concat(f)), ordre: [id], bien: 'Oui ! ' + majuscule(m[1]) + ', ' + nu(id) + '.', non: majuscule(m[1]) + ', ' + nu(id) + '. Ça commence pareil.' };
    }
    if (g === 'devine') { const id = tirer(() => true); return { dit: MOTS[id][3] + ' Qui suis-je ?', choix: melange([id].concat(autour(id, images - 1, () => true))), ordre: [id], bien: 'Oui ! C’est ' + MOTS[id][0] + '.', non: 'C’est ' + MOTS[id][0] + '.' }; }
    const k = n < 3.4 ? 1 : n < 4.8 ? 2 : 3, id = tirer(() => true), l = [id].concat(autour(id, Math.max(images, k + 1) - 1, () => true)), ordre = l.slice(0, k);
    return { dit: k === 1 ? 'Où est ' + MOTS[id][0] + ' ?' : 'Touche ' + ordre.map(x => MOTS[x][0]).join(', puis ') + '.', choix: melange(l), ordre, bien: k === 1 ? 'Oui ! C’est ' + MOTS[id][0] + '.' : 'Oui, dans l’ordre !', non: k === 1 ? majuscule(MOTS[id][0]) + ', c’est ici.' : 'C’était ' + ordre.map(x => MOTS[x][0]).join(', puis ') + '.' };
  }
  const nu = id => MOTS[id][0].replace(/^(la |le |l’)/, '');
  const pions = n => '<span class="pions">' + '<i></i>'.repeat(n) + '</span>';

  function poser(p, g, o) {
    o = o || {}; const q = question(g), compte = g === 'compte';
    return new Promise(fin => {
      let i = 0, rate = false;
      p.innerHTML = '<div class="q-boite oreille"><div class="q-ligne"><button type="button" class="ecoute reecoute" aria-label="Écouter la question">🔊</button><p class="q-enonce">' + A.echappe(q.dit) + '</p></div>' +
        (compte ? '<div class="a-compter">' + q.groupes.map(n => '<span>' + ('<img src="' + src(q.montre) + '" alt="">').repeat(n) + '</span>').join('') + '</div>' : '') +
        '<div class="q-reponses n' + q.choix.length + '">' + q.choix.map(x => '<button type="button" class="q-rep" data-v="' + x + '"' + (compte ? '><b>' + x + '</b>' + pions(x) : ' aria-label="' + A.echappe(MOTS[x][0]) + '"><img src="' + src(x) + '" alt="" draggable="false">') + '</button>').join('') + '</div><div class="q-apres"></div></div>';
      const boutons = A.tous('.q-rep', p), etat = window.Question.enCours = { reponse: String(q.ordre[0]), genre: g }; A.dire(q.dit);
      if (o.pret) o.pret(p, etat);
      p.onclick = async e => {
        if (e.target.closest('.reecoute')) return A.redire(q.dit);
        const b = e.target.closest('.q-rep'); if (!b || b.disabled) return;
        if (b.dataset.v === String(q.ordre[i])) {
          i++; b.disabled = true; b.classList.add('juste'); if (q.ordre.length > 1) b.insertAdjacentHTML('beforeend', '<em>' + i + '</em>');
          if (i < q.ordre.length) { etat.reponse = String(q.ordre[i]); A.son(true); return; }
        } else { rate = true; b.classList.add('faux'); }
        p.onclick = null; boutons.forEach(x => { x.disabled = true; if (rate && q.ordre.map(String).includes(x.dataset.v)) { x.classList.add('juste'); if (q.ordre.length > 1 && !x.querySelector('em')) x.insertAdjacentHTML('beforeend', '<em>' + (q.ordre.map(String).indexOf(x.dataset.v) + 1) + '</em>'); } }); A.tous('.indice', p).forEach(x => x.remove());
        A.son(!rate); if (!rate) Joueurs.points(2); suivre(g, !rate); const titre = GENRES[g][1]; if (compte && rate) compterAvec(p);
        A.un('.q-apres', p).innerHTML = '<p><b' + (rate ? ' class="non"' : '') + '>' + A.echappe(rate ? q.non : q.bien) + '</b></p>' + (rate ? '<button type="button" class="gros suite" aria-label="Suite">➜</button>' : ''); A.dire(rate ? q.non : q.bien);
        const finir = () => { A.taire(); fin({ juste: !rate, titre }); };
        if (rate) { const s = A.un('.suite', p); s.onclick = finir; s.scrollIntoView({ block: 'nearest' }); } else { await attendre(700); await finDeVoix(2600); finir(); }
      };
    });
  }
  // une erreur en comptant : les images s'allument une à une
  async function compterAvec(p) { for (const x of A.tous('.a-compter img', p)) { x.classList.add('compte'); await attendre(520); if (!x.isConnected) return; } }
  // on laisse la voix finir sa phrase, sans l'attendre trop
  async function finDeVoix(max) { for (let t = 0; t < max; t += 120) { try { if (!window.speechSynthesis || !speechSynthesis.speaking) return; } catch (e) { return; } await attendre(120); } }
  return { poser, genres, GENRES, dessin, MOTS, question, niveau, finDeVoix };
})();
