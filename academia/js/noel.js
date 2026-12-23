/* Académia : l'écran du sapin de Noël, ouvert en touchant le sapin de la place (js/jeu/noel_village.js). Le sapin en
   grand et les places de ses cinq boules, une par jour du 20 au 24 décembre : accrochée (de sa couleur), vide, celle
   d'aujourd'hui qui bat. Le Sage parle dans sa bulle (les mots luxembourgeois par les enregistrements de lod.lu), et un
   gros bouton :
   1. du 20 au 24 : une question à la hauteur de l'enfant (js/adaptatif.js, une matière par jour) ; juste, la boule du
      jour est accrochée (une par jour) et sa couleur est dite dans une langue ; fausse, rien n'est perdu, une autre
      question ;
   2. à partir du 25 et jusqu'au 6 janvier : le cadeau s'ouvre, des étincelles selon les boules et l'autocollant du
      sapin dans l'album, une seule fois par Noël ; ensuite, les vœux.
   Toucher une boule accrochée dit sa couleur (une langue après l'autre), le sapin et son étoile disent leur nom. Les
   règles et les dates sont dans js/fetes.js.
   Ce fichier porte aussi la neige (NEIGE) : le champ de flocons que le village et cet écran dessinent chacun à sa
   façon (js/jeu/noel_village.js avec le moteur du jeu, ici sur deux toiles), et le décor du soir de cet écran. */

/* ---------- la neige ----------
   Trois plans, du plus loin au plus près : de petits flocons pâles et lents, des flocons moyens, quelques gros flocons
   flous et rapides qui passent tout près. Chaque flocon tombe à sa vitesse, se balance à son rythme, et tous suivent
   un vent qui change lentement. Les mesures sont en pixels CSS et en secondes ; rien ne se répète (un flocon sorti
   par le bas revient ailleurs en haut) et un changement de taille de l'écran garde les flocons où ils sont.
   1. new NEIGE.Champ(largeur, hauteur, {densite, pose}) ; pose : les flocons du plan lointain se posent au sol au
      bout de quelques secondes (le village vu de haut) au lieu de traverser l'écran (l'écran du sapin, vu de face).
   2. champ.avancer(dt, dx, dy) : dt secondes plus tard, la vue ayant glissé de (dx, dy) ; champ.taille(l, h).
   3. champ.flocons : {plan, d (diamètre), px, py (où le dessiner), a (opacité)} ; NEIGE.dessin(plan, k) : le dessin
      d'un flocon du plan, rond et doux, à k pixels par pixel CSS (son diamètre le plus grand : plan.taille[1]). */
const NEIGE = (() => {
  // part: share of the flakes; taille: diameter; chute: fall speed; balance: sway width; vent: how much of the wind
  // it takes; suit: how much it follows the view when it slides (1: with the ground); net: how sharp its edge is
  const PLANS = [
    {nom: "loin", part: .46, taille: [2.6, 4.2], chute: [16, 27], alpha: [.6, .92], balance: [2, 5], vent: .4, suit: 1, net: .9},
    {nom: "milieu", part: .38, taille: [4.6, 7.4], chute: [34, 52], alpha: [.8, 1], balance: [5, 11], vent: .75, suit: 1.08, net: .7},
    {nom: "pres", part: .16, taille: [11, 19], chute: [66, 98], alpha: [.5, .8], balance: [9, 18], vent: 1.25, suit: 1.25, net: .22}
  ];
  const MARGE = 28, PAR_100000 = 11.5, MINI = 22, MAXI = 170;   // flakes per 100 000 px² of screen
  const entre = (a, b) => a + Math.random() * (b - a);
  const tour = (v, n) => ((v % n) + n) % n;

  class Champ {
    constructor(largeur, hauteur, {densite = 1, pose = false} = {}){
      this.densite = densite; this.pose = pose; this.t = entre(0, 200); this.flocons = []; this.retire = null;
      this.l = Math.max(1, largeur); this.h = Math.max(1, hauteur);
      this.taille(largeur, hauteur);
    }
    // a new flake, anywhere over the view (the snow is already falling when the screen opens)
    flocon(){
      const r = Math.random(), plan = r < PLANS[0].part ? PLANS[0] : r < PLANS[0].part + PLANS[1].part ? PLANS[1] : PLANS[2];
      const k = Math.random(), f = {plan, d: plan.taille[0] + k * (plan.taille[1] - plan.taille[0]),
        v: entre(...plan.chute) * (.85 + .3 * k), a0: entre(...plan.alpha), am: entre(...plan.balance), om: entre(.5, 1.25), ph: entre(0, 6.283),
        x: entre(-MARGE, this.l + MARGE), y: entre(-MARGE, this.h + MARGE), vie: 0, age: 0, a: 0, px: 0, py: 0};
      if (this.pose && plan === PLANS[0]) { f.vie = entre(4.5, 9); f.age = entre(0, f.vie); }
      f.a = f.a0;
      return f;
    }
    // the view's size: the flakes keep their place on the screen, a wider view gets more of them
    taille(largeur, hauteur){
      const l = Math.max(1, largeur), h = Math.max(1, hauteur), kx = (l + 2 * MARGE) / (this.l + 2 * MARGE), ky = (h + 2 * MARGE) / (this.h + 2 * MARGE);
      this.flocons.forEach(f => { f.x = (f.x + MARGE) * kx - MARGE; f.y = (f.y + MARGE) * ky - MARGE; });
      this.l = l; this.h = h;
      const n = Math.round(Math.min(MAXI, Math.max(MINI, l * h / 100000 * PAR_100000)) * this.densite);
      while (this.flocons.length < n) this.flocons.push(this.flocon());
      while (this.flocons.length > n) { const f = this.flocons.pop(); if (this.retire) this.retire(f); }
    }
    avancer(dt, dx = 0, dy = 0){
      dt = Math.min(Math.max(dt, 0), .05);   // a long frame (the tablet was busy): the snow waits, it does not jump
      const t = this.t += dt, L = this.l + 2 * MARGE, H = this.h + 2 * MARGE;
      const vent = 4 + 10 * Math.sin(t * .13) + 6 * Math.sin(t * .051 + 2) + 3 * Math.sin(t * .31 + .7);   // px/s, to the right
      for (const f of this.flocons) {
        const P = f.plan;
        f.x += vent * P.vent * dt - dx * P.suit;
        f.y += f.v * (1 + .1 * Math.sin(f.om * 1.7 * t + f.ph)) * dt - dy * P.suit;
        if (f.vie) {   // it comes down on the ground: it fades there, another one appears elsewhere
          f.age += dt;
          if (f.age >= f.vie) { f.age = 0; f.vie = entre(4.5, 9); f.x = entre(-MARGE, this.l + MARGE); f.y = entre(-MARGE, this.h + MARGE); }
          f.a = f.a0 * Math.min(1, f.age / .7, (f.vie - f.age) / .9);
        } else if (f.y > this.h + MARGE && Math.abs(dy) < 4) { f.y -= H; f.x = entre(-MARGE, this.l + MARGE); }   // out at the bottom: back at the top, elsewhere
        f.x = tour(f.x + MARGE, L) - MARGE; f.y = tour(f.y + MARGE, H) - MARGE;
        f.px = f.x + f.am * (Math.sin(f.om * t + f.ph) + .3 * Math.sin(f.om * 2.3 * t + 1.7 * f.ph));
        f.py = f.y;
      }
    }
  }
  // a flake of a plane: a soft white disc inside a faint grey-blue halo, so that it shows on the pale paths and on
  // the snow as well as on the grass; the nearest ones are out of focus, all halo
  function dessin(plan, k){
    const r = plan.taille[1] / 2 * k, m = 2, t = Math.ceil(2 * r) + 2 * m, c = document.createElement("canvas");
    c.width = c.height = t;
    const g = c.getContext("2d"), n = plan.net, coeur = n * .62;
    const disque = (stops) => { const d = g.createRadialGradient(t / 2, t / 2, 0, t / 2, t / 2, r); stops.forEach(([o, col]) => d.addColorStop(o, col)); g.fillStyle = d; g.fillRect(0, 0, t, t); };
    disque([[0, "rgba(108,134,190,0)"], [coeur * .8, "rgba(108,134,190,.3)"], [coeur + (1 - coeur) * .45, "rgba(108,134,190,.16)"], [1, "rgba(108,134,190,0)"]]);
    disque([[0, "rgba(255,255,255,1)"], [coeur, "rgba(255,255,255,.97)"], [coeur + (1 - coeur) * .55, "rgba(240,246,255,.42)"], [1, "rgba(226,238,255,0)"]]);
    return c;
  }
  return {PLANS, Champ, dessin};
})();

if (!ECRANS.includes("noel")) ECRANS.push("noel");
const ECRAN_NOEL = {occupe: false, ouvert: false, tours: {}};
const BOULE_FEMININ = {rouge: "rouge", bleu: "bleue", jaune: "jaune", violet: "violette", blanc: "blanche"};

function annoncerNoel(texte, langue = "lb"){
  ecrireIcones($("bulleNoel"), affiche(texte));
  return direMixte(texte, {langue});
}
/* ---------- le décor de l'écran : un soir d'hiver ----------
   Posé une fois derrière le sapin, avec les dessins des fonds de combat (assets/<qualité>/fonds, déjà dans le jeu) :
   la lune, des étoiles qui clignent, deux montagnes, des sapins enneigés, une maison aux fenêtres éclairées sur la
   colline. Sur le sapin, une lueur par ampoule (NOEL_LUMIERES, js/jeu/noel_village.js). Deux toiles pour la neige :
   le plan lointain derrière le sapin, les deux autres devant lui, sous la bulle et le bouton. */
const NEIGE_NOEL = {champ: null, image: 0, dernier: 0, k: 1, dessins: null};
function preparerDecorNoel(){
  if ($("noelDecor")) return;
  const ecran = $("noel"), d = el("div", "noel-decor"), fonds = n => `${DOSSIER_HD}/fonds/${n}.png`;
  d.id = "noelDecor"; d.setAttribute("aria-hidden", "true");
  const image = (classe, nom, style) => { const i = el("img", classe); i.alt = ""; i.src = fonds(nom); if (style) i.style.cssText = style; d.append(i); return i; };
  image("noel-lune", "lune");
  // stars: each at its place, twinkling at its own pace (the same every time)
  [[6, 30, 1], [14, 8, .7], [22, 22, .8], [29, 5, 1], [36, 16, .6], [43, 27, .8], [52, 7, .9], [60, 20, .7], [67, 6, .6], [73, 30, .9], [81, 13, 1], [89, 26, .7], [95, 8, .8], [47, 38, .6], [18, 40, .7], [85, 41, .6]]
    .forEach(([x, y, t], i) => image("noel-astre", "etoile", `left:${x}%; top:${y}%; --t:${t}; animation-delay:${-(i * 1.37 % 5).toFixed(2)}s; animation-duration:${(3.2 + i * .83 % 3).toFixed(2)}s`));
  image("noel-mont", "loin_montagne2", "left:4%; --l:58"); image("noel-mont", "loin_montagne1", "right:2%; --l:66");
  d.append(el("div", "noel-colline"));
  image("noel-chalet", "maison");
  [["sapin_neige", 3, 30, 0], ["loin_sapin", 12.5, 21, 1.5], ["sapin_neige", 84, 24, 1], ["sapin_neige", 93, 33, -1], ["loin_sapin", 76, 19, 2]]
    .forEach(([n, x, h, y]) => image("noel-arbre", n, `left:${x}%; --h:${h}; --y:${y}`));
  d.append(el("div", "noel-sol"));
  const arriere = el("canvas", "noel-neige"), avant = el("canvas", "noel-neige avant");
  arriere.id = "noelNeigeLoin"; avant.id = "noelNeigePres";
  [arriere, avant].forEach(c => c.setAttribute("aria-hidden", "true"));
  ecran.prepend(d, arriere);
  ecran.querySelector(".noel-corps").after(avant);
  // the tree's bulbs, each glowing softly in its colour
  const lumieres = el("div", "noel-lumieres"), teintes = ["#FF5A6A", "#FFD84D", "#5FB8FF", "#FF8FD0", "#FFF3B0"];
  lumieres.setAttribute("aria-hidden", "true");
  (typeof NOEL_LUMIERES === "object" ? NOEL_LUMIERES : []).forEach(([x, y], i) => {
    const l = el("i"); l.style.cssText = `left:${x / 288 * 100}%; top:${y / NOEL_HAUTEUR * 100}%; --c:${teintes[i % teintes.length]}; animation-delay:${-(i * .47 % 3).toFixed(2)}s; animation-duration:${(2.6 + i * .37 % 1.8).toFixed(2)}s`;
    lumieres.append(l);
  });
  $("noelSapinImage").after(lumieres);
}
// the snow falls while the screen is open; in calm mode, flakes hang still in the evening air
function lancerNeigeNoel(){
  const N = NEIGE_NOEL, toiles = [$("noelNeigeLoin"), $("noelNeigePres")];
  if (!toiles[0] || N.image) return;
  const leger = QUALITE === "leger", k = N.k = leger ? 1 : Math.min(2, devicePixelRatio || 1);
  if (!N.dessins) N.dessins = NEIGE.PLANS.map(p => NEIGE.dessin(p, k));
  const caler = () => {
    const l = innerWidth, h = innerHeight;
    toiles.forEach(c => { if (c.width !== Math.round(l * k) || c.height !== Math.round(h * k)) { c.width = Math.round(l * k); c.height = Math.round(h * k); } });
    if (N.champ) N.champ.taille(l, h); else N.champ = new NEIGE.Champ(l, h, {densite: leger ? .55 : 1});
  };
  const dessiner = () => {
    const g = toiles.map(c => c.getContext("2d"));
    g.forEach((x, i) => x.clearRect(0, 0, toiles[i].width, toiles[i].height));
    for (const f of N.champ.flocons) {
      const i = NEIGE.PLANS.indexOf(f.plan), x = g[i === 0 && !leger ? 0 : 1], im = N.dessins[i], t = im.width * f.d / f.plan.taille[1];
      x.globalAlpha = f.a; x.drawImage(im, f.px * k - t / 2, f.py * k - t / 2, t, t);
    }
  };
  caler(); N.caler = caler; addEventListener("resize", caler);
  N.champ.avancer(0); dessiner();
  if (calme()) { N.image = -1; N.redessiner = () => { caler(); N.champ.avancer(0); dessiner(); }; addEventListener("resize", N.redessiner); return; }
  N.dernier = 0;
  const tour = t => {
    N.champ.avancer(N.dernier ? (t - N.dernier) / 1000 : 0); N.dernier = t;
    dessiner();
    N.image = requestAnimationFrame(tour);
  };
  N.image = requestAnimationFrame(tour);
}
function arreterNeigeNoel(){
  const N = NEIGE_NOEL;
  if (N.image > 0) cancelAnimationFrame(N.image);
  if (N.caler) removeEventListener("resize", N.caler);
  if (N.redessiner) removeEventListener("resize", N.redessiner);
  N.image = 0; N.caler = N.redessiner = null;
}
// the screen closed: its snow stops. While it is open it hides the whole village, which is then not drawn (it goes on
// living): the tablet draws one scene, not two
document.addEventListener("ecran", e => {
  if (e.detail !== "noel") arreterNeigeNoel();
  const m = typeof JEU === "object" && JEU.scene.getScene("monde");
  if (m && m.sys && m.sys.settings.visible === (e.detail === "noel")) m.sys.setVisible(e.detail !== "noel");
});

function ouvrirNoel(){
  const p = P(); if (!p || !momentNoel(p)) return;
  preparerDecorNoel();
  montrer("noel");
  lancerNeigeNoel();
  imageReessayee($("noelPortrait"), `${DOSSIER_HD}/portraits/sage.png`);
  imageReessayee($("noelSapinImage"), `${dossierPlace()}sapin_noel.png`);
  $("panneauNoel").classList.add("cache");
  $("noelCadeau").hidden = true; ECRAN_NOEL.ouvert = false;
  dessinerNoel();
  const m = momentNoel(p), n = etatNoel(p).boules.length, petit = p.age <= 5;
  if (m === "cadeau") {
    const brille = n > 1 ? `Tes ${n} boules brillent sur le sapin, et il a` : n ? "Ta boule brille sur le sapin, et il a" : "Le sapin a";
    annoncerNoel(`${moisJourFete() === NOEL.jour ? "« Chrëschtdag » ! C'est Noël. " : ""}${brille} un cadeau pour toi. Touche le bouton pour l'ouvrir !`);
  } else if (m === "fete") direVoeux(p);
  else if (bouleDuJourAccrochee(p)) annoncerNoel(moisJourFete() === NOEL.veille ? "Ta dernière boule est accrochée, bravo ! Demain, c'est Noël : reviens voir le sapin."
    : "Ta boule d'aujourd'hui est accrochée, bravo ! Reviens demain pour la suivante.");
  else annoncerNoel(petit ? "Voici le sapin de Noël, « Chrëschtbeemchen » ! Touche le gros bouton : une bonne réponse accroche la boule d'aujourd'hui."
    : "Voici le sapin de Noël : en luxembourgeois, « Chrëschtbeemchen ». Chaque jour jusqu'au 24 décembre, une bonne réponse y accroche une boule, une « Kugel » !");
}
function fermerNoel(){
  if (ECRAN_NOEL.occupe) return;
  taire(); window.__calme = performance.now() + 250;
  montrer("monde");
  if (typeof majBarre === "function") majBarre();
}
// the wishes, once the gift is taken: « joyeux Noël », « bonne année » from the 1st of January, in the day's language
function direVoeux(p = P()){
  const v = voeuNoel(), suite = etatNoel(p).boules.length ? "Touche une boule : elle te dit sa couleur." : "Touche le sapin : il te dit son nom.";
  if (!v) return annoncerNoel(`Joyeux Noël ! ${suite}`);
  return annoncerNoel(`« ${v.mot.replace(/[!?.]+$/, "")} » ! ${v.cle === "bonne_annee" ? "Bonne année" : "Joyeux Noël"} ! ${suite}`, v.langue);
}

function dessinerNoel(){
  const p = P(), m = momentNoel(p), cadeau = m === "cadeau";
  $("noelEtincelles").textContent = p.etincelles;
  $("noel").dataset.moment = m || "";
  $("noelBoules").replaceChildren(...boulesNoel(p).map((b, i) => {
    const v = el("button", "boule-noel"), [hx, hy] = NOEL_BOULES[i];
    v.type = "button";
    v.dataset.etat = b.accrochee ? "accrochee" : b.aujourdhui ? "jour" : b.passe ? "passe" : "avenir";
    v.dataset.jour = b.jour; v.dataset.couleur = b.couleur;
    v.style.left = `${hx / 288 * 100}%`; v.style.top = `${hy / NOEL_HAUTEUR * 100}%`;
    v.setAttribute("aria-label", b.accrochee ? `La boule ${BOULE_FEMININ[b.couleur]}` : `La boule du ${b.jour} décembre`);
    if (b.accrochee) { const im = el("img"); im.alt = ""; im.src = `${dossierPlace()}boule_${b.couleur}.png`; v.append(im); }
    v.onclick = () => toucherBoule(i);
    return v;
  }));
  const b = $("btnNoel");
  b.replaceChildren(); b.className = "gros vert";
  if (ECRAN_NOEL.ouvert || !m || m === "fete") { b.dataset.etat = "fini"; b.append("Continuer ", iconeDom("suivant")); b.setAttribute("aria-label", "Continuer"); }
  else if (cadeau) { b.dataset.etat = "cadeau"; b.append(iconeDom("cadeau"), " Ouvrir"); b.setAttribute("aria-label", "Ouvrir le cadeau"); }
  else if (bouleDuJourAccrochee(p)) { b.dataset.etat = "demain"; b.classList.add("attente"); b.append(iconeDom("boule"), " Demain"); b.setAttribute("aria-label", "Reviens demain"); }
  else { b.dataset.etat = "question"; b.append(iconeDom("boule"), " Question"); b.setAttribute("aria-label", "Une question pour la boule du jour"); }
}

// a ball's colour in a language, by its recording: the day's language first, then each touch the next one
function couleurBoule(couleur, tour){
  const d = LANGUES_JOUR.indexOf(langueDuJour()) + (tour || 0);
  for (let k = 0; k < LANGUES_JOUR.length; k++) { const m = motDuJeu(couleur, LANGUES_JOUR[(d + k) % LANGUES_JOUR.length]); if (m) return m; }
  return null;
}
const boutonBoule = i => $("noelBoules").children[i] || null;
function toucherBoule(i){
  if (ECRAN_NOEL.occupe) return;
  const b = boulesNoel()[i], v = boutonBoule(i);
  if (!b) return;
  sfx.tap();
  if (b.accrochee) {
    const t = ECRAN_NOEL.tours[b.couleur] = (ECRAN_NOEL.tours[b.couleur] ?? -1) + 1, m = couleurBoule(b.couleur, t);
    if (v && !calme()) v.animate([{transform: "translate(-50%, -57%) rotate(0)"}, {transform: "translate(-50%, -57%) rotate(12deg)"},
      {transform: "translate(-50%, -57%) rotate(-10deg)"}, {transform: "translate(-50%, -57%) rotate(0)"}], {duration: 700});
    if (!m) return;
    taire(); bulleMot(v, m); direMot(m);
    return;
  }
  if (b.aujourdhui && $("btnNoel").dataset.etat === "question") return boutonNoel();
  annoncerNoel(!b.passe ? "Celle-là, c'est pour un autre jour !" : bouleDuJourAccrochee() ? "Une boule par jour : reviens demain pour la suivante !"
    : "Une boule par jour : accroche celle d'aujourd'hui !");
}
// the tree or its star touched: its name in Luxembourgish, by its recording
function toucherSapin(cle, ancre){
  if (ECRAN_NOEL.occupe) return;
  const m = motDuJeu(cle, "lb");
  sfx.tap();
  if (!m) return;
  taire(); bulleMot(ancre, m); direMot(m);
}

// a question of the child's level; the subject changes with the day
function questionNoel(){
  const ms = REGIONS.map(r => r.matiere), d = Number(moisJourFete().slice(3)) || 0;
  for (let k = 0; k < ms.length; k++) { const q = tirer(ms[(d + k) % ms.length], "rapide"); if (q) return q; }
  return null;
}
async function boutonNoel(){
  if (ECRAN_NOEL.occupe) return;
  sfx.tap();
  const etat = $("btnNoel").dataset.etat, p = P();
  if (etat === "fini") return fermerNoel();
  if (etat === "cadeau") return ouvrirCadeauNoel();
  if (etat === "demain") return annoncerNoel("Ta boule d'aujourd'hui est déjà accrochée. Reviens demain !");
  const q = questionNoel();
  if (!q) return annoncerNoel("Pas de question pour l'instant : reviens dans un moment !");
  ECRAN_NOEL.occupe = true;
  const panneau = $("panneauNoel"), ecran = $("noel");
  ecran.classList.add("question");
  try {
    const r = await poserQuestion(panneau, q, {titre: "La boule du jour", jokers: false});
    noter(q, r.juste);
    panneau.classList.add("cache"); ecran.classList.remove("question");
    if (!r.juste) return annoncerNoel("Presque ! Rien n'est perdu : touche le bouton pour une autre question.");
    const b = bouleDuJour();
    if (!b || !accrocherBoule(p)) { dessinerNoel(); return annoncerNoel("Bravo, c'est juste !"); }   // the day changed during the question
    dessinerNoel();
    sfx.niveau(); if (typeof jouerSon === "function") jouerSon("scintille");
    const v = boutonBoule(b.index);
    if (v && !calme()) { const r2 = v.getBoundingClientRect(); jaillir(r2.left + r2.width / 2, r2.top + r2.height / 2, {pieces: ["etoile_p", "etincelle_p"], n: 12}); }
    const fin = moisJourFete() === NOEL.veille ? " Demain, c'est Noël : reviens voir le sapin !" : " Reviens demain pour la suivante !";
    apresRedit(() => $("noel").hidden ? null : direBouleAccrochee(b, v, fin));
  } finally {
    ECRAN_NOEL.occupe = false; panneau.classList.add("cache"); ecran.classList.remove("question");
  }
}
// « Bravo ! Ta boule bleue est accrochée. En anglais, bleu se dit « blue » ! », the colour by its recording
function direBouleAccrochee(b, v, fin){
  const m = couleurBoule(b.couleur, 0), debut = `Bravo ! Ta boule ${BOULE_FEMININ[b.couleur]} est accrochée.`;
  if (!m) return annoncerNoel(debut + fin);
  ECRAN_NOEL.tours[b.couleur] = 0;
  if (v) bulleMot(v, m, {ms: 4500});
  return annoncerNoel(`${debut} En ${m.nom}, ${b.couleur} se dit « ${m.mot} » !${fin}`, m.langue);
}
// the tree's gift: the étincelles and the sticker, shown and said
function ouvrirCadeauNoel(){
  const g = donnerCadeauNoel();
  if (!g) return fermerNoel();
  ECRAN_NOEL.ouvert = true;
  const z = $("noelCadeau"), im = el("img"), t = el("b");
  im.alt = ""; im.src = AUTOCOLLANTS[NOEL.autocollant].image;
  t.append("+" + g.etincelles + " ", iconeDom("etincelle"));
  z.replaceChildren(im, t); z.hidden = false;
  dessinerNoel();
  sfx.victoire();
  if (!calme()) { const r = z.getBoundingClientRect(); jaillir(r.left + r.width / 2, r.top + r.height / 2, {pieces: ["etoile", "etincelle", "etoile_p"], n: 24}); }
  annoncerNoel(P().age <= 5 ? `${g.etincelles} étincelles et l'autocollant du sapin pour toi ! « Schéi Chrëschtdeeg » !`
    : `${g.etincelles} étincelles pour toi, et l'autocollant du sapin dans ton album ! Un cadeau, en luxembourgeois, c'est un « Kaddo ». « Schéi Chrëschtdeeg » !`);
}

// the screen's buttons; Escape on a PC and the back button of the Android app close it through FERMETURES (js/demarrage.js)
$("btnFermerNoel").onclick = () => { sfx.tap(); fermerNoel(); };
$("btnNoel").onclick = () => boutonNoel();
$("noelSapinImage").onclick = () => toucherSapin("sapin", $("noelSapinImage"));
$("noelEtoile").onclick = () => toucherSapin("etoile_sapin", $("noelEtoile"));
