/* Académia : la scène de l'accueil (refonte « Plein jour »). Un paysage composé et net derrière l'accueil, la création
   du Gardien et le choix du compagnon : ciel, nuages, montagnes, l'Arbre-Monde et le village (une seule image,
   assets/moderne/village_ete.webp ou village_hiver.webp pendant les fêtes de Noël), deux Gardiens et les compagnons.
   Il remplace la photo floue du village (js/jeu/vitrine.js), qui n'est plus prise : l'accueil est prêt plus vite.
   Toute la mise en page est dans style_moderne.css ; tout s'arrête quand un autre écran s'ouvre (la scène est cachée). */
(() => {
  const ECRANS_SCENE = ["accueil", "creation", "choix"];
  const hiver = typeof noelIci === "function" && noelIci();
  if (typeof preparerVitrine === "function") preparerVitrine.fait = true;   // no photo of the village any more
  const scene = document.createElement("div");
  scene.id = "sceneAccueil"; scene.className = hiver ? "hiver" : ""; scene.setAttribute("aria-hidden", "true");
  const nuages = [1, 2, 3, 4, 1].map((n, i) => `<i class="sc-nuage n${i + 1}" style="background-image:url(${DOSSIER_HD}/fonds/nuage${n}.webp)"></i>`).join("");
  const flocons = hiver ? `<div class="sc-neige">${Array.from({length: 9}, (_, i) =>
    `<i style="left:${(i * 37 + 5) % 100}%;--d:${9 + (i * 7) % 8}s;--r:${-(i * 13) % 17}s;--t:${6 + (i * 5) % 6}px;--x:${((i * 29) % 90) - 45}px"></i>`).join("")}</div>` : "";
  // devant les Gardiens, un muret de pierres sèches (coiffé de neige l'hiver, de mousse et de fleurs l'été)
  const muret = `<svg class="sc-muret" viewBox="0 0 400 112"><path d="M4 30Q4 16 18 16H382Q396 16 396 30V108H4Z" fill="#7F8C9A"/><rect x="6" y="24" width="51" height="24" rx="9" fill="#B9C2CC"/><rect x="62" y="24" width="59" height="24" rx="9" fill="#B1BBC6"/><rect x="126" y="24" width="41" height="24" rx="9" fill="#C6CDD4"/><rect x="172" y="24" width="67" height="24" rx="9" fill="#A9B4C0"/><rect x="244" y="24" width="67" height="24" rx="9" fill="#A9B4C0"/><rect x="316" y="24" width="51" height="24" rx="9" fill="#B9C2CC"/><rect x="24" y="51" width="41" height="24" rx="9" fill="#B1BBC6"/><rect x="70" y="51" width="41" height="24" rx="9" fill="#C6CDD4"/><rect x="116" y="51" width="67" height="24" rx="9" fill="#C6CDD4"/><rect x="188" y="51" width="59" height="24" rx="9" fill="#A9B4C0"/><rect x="252" y="51" width="41" height="24" rx="9" fill="#B9C2CC"/><rect x="298" y="51" width="51" height="24" rx="9" fill="#B1BBC6"/><rect x="354" y="51" width="35" height="24" rx="9" fill="#B1BBC6"/><rect x="10" y="78" width="59" height="26" rx="9" fill="#C6CDD4"/><rect x="74" y="78" width="51" height="26" rx="9" fill="#A9B4C0"/><rect x="130" y="78" width="41" height="26" rx="9" fill="#B9C2CC"/><rect x="176" y="78" width="59" height="26" rx="9" fill="#B9C2CC"/><rect x="240" y="78" width="51" height="26" rx="9" fill="#B1BBC6"/><rect x="296" y="78" width="41" height="26" rx="9" fill="#C6CDD4"/><rect x="342" y="78" width="47" height="26" rx="9" fill="#A9B4C0"/>`
    + (hiver ? `<path d="M-2 30C-4 8 24 2 60 6C110 -2 160 4 205 3C255 -3 300 5 345 3C384 0 406 10 402 31C392 42 380 28 366 30C350 44 336 32 318 30C296 40 280 28 258 31C238 44 220 30 198 31C176 40 160 30 138 30C118 43 100 31 82 31C62 40 48 30 32 31C18 42 4 42 -2 30Z" fill="#BCD7EC"/><path d="M-2 25C-4 4 24 -2 60 2C110 -5 160 0 205 0C255 -5 300 1 345 0C384 -3 406 6 402 26C392 36 380 22 366 24C350 37 336 26 318 24C296 33 280 22 258 25C238 37 220 24 198 25C176 33 160 24 138 24C118 36 100 25 82 25C62 33 48 24 32 25C18 35 4 35 -2 25Z" fill="#FFF"/>`
      : `<path d="M0 26C0 10 14 8 40 9H360C388 7 402 12 400 27C384 34 376 22 360 23C340 34 326 22 300 23C276 30 250 21 226 23C200 34 180 22 150 23C128 30 104 21 84 23C62 33 44 22 28 24C16 32 4 32 0 26Z" fill="#3F9A4B"/>`) + "</svg>";
  // création et choix : des bosquets aux deux coins, au premier plan, à la place du village que la carte cachait
  const plante = n => `<img src="${DOSSIER_HD}/fonds/${n}.webp" alt="">`;
  const bord = c => `<div class="sc-bord ${c}">${(hiver ? ["sapin_neige", "sapin_neige", "cailloux"] : ["sapin", "sapin", "buisson_fleuri", "fleurs_rose"]).map(plante).join("")}</div>`;
  scene.innerHTML = `<div class="sc-soleil"></div>${nuages}
    <img class="sc-mont m1" src="${DOSSIER_HD}/fonds/loin_montagne1.webp" alt=""><img class="sc-mont m2" src="${DOSSIER_HD}/fonds/loin_montagne2.webp" alt="">
    <svg class="sc-colline c1" viewBox="0 0 1200 200" preserveAspectRatio="none"><path d="M0 90C200 20 380 10 600 70S1020 120 1200 50V200H0Z"/></svg>
    <svg class="sc-colline c2" viewBox="0 0 1200 200" preserveAspectRatio="none"><path d="M0 60C260 0 460 40 660 100S1040 130 1200 90V200H0Z"/></svg>
    <img class="sc-village" src="assets/moderne/village_${hiver ? "hiver" : "ete"}.webp" alt="">
    <svg class="sc-colline c3" viewBox="0 0 1200 200" preserveAspectRatio="none"><path d="M0 40C240 -10 520 20 760 60S1080 60 1200 30V200H0Z"/></svg>
    <div class="sc-sol"></div><div class="sc-heros"><img src="assets/moderne/gardien_1.webp" alt=""><img src="assets/moderne/gardien_2.webp" alt=""></div>${muret}${bord("g")}${bord("d")}${flocons}`;
  document.getElementById("jeu").after(scene);
  function voir(id){
    const ici = ECRANS_SCENE.includes(id);
    scene.hidden = !ici; scene.dataset.ecran = id;
  }
  document.addEventListener("ecran", e => voir(e.detail));
  voir(typeof ecranCourant === "string" && ecranCourant ? ecranCourant : "accueil");
})();
