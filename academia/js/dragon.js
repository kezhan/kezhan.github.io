/* Académia : le dragon de jade, le seul compagnon sans maison. Un œuf attend dans le sac ; il éclot au village dès que l'équipe
   compte trois amis (tout de suite pour qui les a déjà). Il a quatre formes, aux niveaux 1, 15, 30 et 45 (js/compagnons.js),
   et les mêmes noms que l'ami du chinois dans L'école des langues (jeu-langues/). */
const AMIS_OEUF = 3;
const DRAGON_NOMS = ["Xiaolong veut dire « petit dragon », en chinois.", "Yulong veut dire « dragon de jade », en chinois.",
  "Feilong veut dire « dragon qui vole », en chinois.", "Tianlong veut dire « dragon du ciel », en chinois."];
const oeufPret = (p = P()) => !!p && !p.compagnons.some(c => c.famille === "long") && p.compagnons.length >= AMIS_OEUF;
const OEUF_SVG = `<svg viewBox="0 0 120 150" aria-hidden="true"><defs><radialGradient id="oeufJade" cx=".38" cy=".3" r=".85"><stop offset="0" stop-color="#B9F5DC"/><stop offset=".5" stop-color="#45C196"/><stop offset="1" stop-color="#1C7F60"/></radialGradient></defs>
  <path d="M60 6C92 6 114 56 114 90a54 54 0 0 1-108 0C6 56 28 6 60 6z" fill="url(#oeufJade)" stroke="#143A33" stroke-width="5"/>
  <g fill="none" stroke="#FFD45C" stroke-width="5" stroke-linecap="round"><path d="M22 98c10-14 24-14 26-2s-14 14-14 4M98 98c-10-14-24-14-26-2s14 14 14 4M60 118c-12 0-12 14 0 14s12-14 0-14"/></g>
  <g fill="#fff" opacity=".55"><path d="M34 40c4-10 10-16 16-18-2 10-8 18-16 18z"/></g><path class="fente" d="M12 74l16 10 14-14 16 15 16-14 14 14 20-12" fill="none" stroke="#143A33" stroke-width="4.500" stroke-linejoin="round" stroke-linecap="round"/></svg>`;

async function sceneOeuf(){
  const p = P(), niveau = Math.max(1, Math.min(14, Math.min(...p.compagnons.map(c => c.niveau)))), bebe = ajouterCompagnon("long", niveau);
  if (!bebe) return;      // toujours sa première forme : l'enfant verra les trois autres
  const M = ouvrirMoment("oeuf"), nom = nomCompagnon(bebe);
  M.m.innerHTML = fondMoment() + `<p class="titre-moment"></p><div class="scene-moment"><div class="coquille-oeuf">${OEUF_SVG}</div><div class="forme libre"></div></div>`
    + `<p class="nom-moment"></p><p class="sous-moment"></p><div class="boutons-moment"></div>`;
  const H = Math.round(Math.max(120, Math.min(innerHeight * .4, innerWidth * .58, 320))), oeuf = M.q(".coquille-oeuf"), libre = M.q(".forme.libre");
  M.q(".scene-moment").style.height = Math.round(H * 1.1) + "px"; oeuf.style.height = Math.round(H * .8) + "px"; libre.append(spriteCompagnon(bebe, H));
  const titre = "Oh ! Un œuf bouge dans ton sac !"; M.q(".titre-moment").textContent = affiche(titre); dire(titre);
  await M.attendre(1300);
  for (const [a, ms] of [[5, 420], [8, 380], [12, 420]]) {      // il remue trois fois, de plus en plus fort, et se fend
    await M.animer(oeuf, [0, a, -a, a * .6, 0].map(d => ({transform: `translateX(-50%) rotate(${d}deg)`})), {duration: ms, easing: "ease-in-out"});
    if (a === 8) oeuf.classList.add("fendu"); await M.attendre(260);
  }
  if (typeof jouerSon === "function") jouerSon("compagnon");
  const [x, y] = centre(oeuf);
  if (!calme()) jaillir(x, y, {pieces: ["etoile", "etincelle", "coeur_p", "etoile_p"], n: 22, angle: [0, 360], gravite: 500, vitesse: [220, 480], taille: [16, 32], z: 62, parent: M.m});
  oeuf.classList.add("ouvert"); libre.classList.add("nee");
  const n = M.q(".nom-moment"), s = M.q(".sous-moment"); n.textContent = affiche(`${nom} !`); n.classList.add("vu");
  s.textContent = affiche("Un petit dragon de jade. Il a quatre formes !"); s.classList.add("vu");
  apresRedit(() => dire(`Voici ${nom}, un petit dragon ! ${DRAGON_NOMS[0]} Il grandira avec toi, et il a quatre formes !`));
  await M.attendre(700);
  const choix = await M.boutons([{texte: "⚔️ Avec moi !", valeur: "moi", cls: "avec-moi"}, {texte: "🎒 Dans le sac", valeur: "sac", cls: "gris dans-sac"}]);
  if (choix === "moi") { p.actif = bebe.id; sauver(); }
  libre.classList.add(choix === "moi" ? "content" : "range"); await M.attendre(600); taire(); M.fermer();
  const m = JEU.scene.getScene("monde"); if (m && m.sys.isActive() && m.majCompagnon) m.majCompagnon();
}
