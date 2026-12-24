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
  const nuages = [1, 2, 3, 4, 1].map((n, i) => `<i class="sc-nuage n${i + 1}" style="background-image:url(${DOSSIER_HD}/fonds/nuage${n}.png)"></i>`).join("");
  const flocons = hiver ? `<div class="sc-neige">${Array.from({length: 18}, (_, i) =>
    `<i style="left:${(i * 37 + 5) % 100}%;--d:${9 + (i * 7) % 8}s;--r:${-(i * 13) % 17}s;--t:${5 + (i * 5) % 6}px;--x:${((i * 29) % 90) - 45}px"></i>`).join("")}</div>` : "";
  scene.innerHTML = `<div class="sc-soleil"></div>${nuages}
    <img class="sc-mont m1" src="${DOSSIER_HD}/fonds/loin_montagne1.png" alt=""><img class="sc-mont m2" src="${DOSSIER_HD}/fonds/loin_montagne2.png" alt="">
    <svg class="sc-colline c1" viewBox="0 0 1200 200" preserveAspectRatio="none"><path d="M0 90C200 20 380 10 600 70S1020 120 1200 50V200H0Z"/></svg>
    <svg class="sc-colline c2" viewBox="0 0 1200 200" preserveAspectRatio="none"><path d="M0 60C260 0 460 40 660 100S1040 130 1200 90V200H0Z"/></svg>
    <img class="sc-village" src="assets/moderne/village_${hiver ? "hiver" : "ete"}.webp" alt="">
    <svg class="sc-colline c3" viewBox="0 0 1200 200" preserveAspectRatio="none"><path d="M0 40C240 -10 520 20 760 60S1080 60 1200 30V200H0Z"/></svg>
    <div class="sc-sol"></div><div class="sc-heros"><img src="assets/moderne/gardien_1.webp" alt=""><img src="assets/moderne/gardien_2.webp" alt=""></div>${flocons}`;
  document.getElementById("jeu").after(scene);
  function voir(id){
    const ici = ECRANS_SCENE.includes(id);
    scene.hidden = !ici; scene.dataset.ecran = id;
  }
  document.addEventListener("ecran", e => voir(e.detail));
  voir(typeof ecranCourant === "string" && ecranCourant ? ecranCourant : "accueil");
})();
