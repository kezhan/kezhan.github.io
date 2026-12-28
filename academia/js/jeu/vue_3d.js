/* Académia : le choix de la vue, 2D ou 3D (bouton en haut, à côté du sac ; gardé dans ce navigateur). La 2D est la vue de
   départ : elle demande moins à la tablette. Rien de la 3D n'est téléchargé avant qu'on la choisisse (js/jeu3d/monde3d.js).
   La 3D ne remplace que l'image du village : si elle ne peut pas s'ouvrir, la 2D revient seule et le jeu continue. */
const CLE_VUE = "academia.vue";
const VUE = {
  mode: (() => { try { return localStorage.getItem(CLE_VUE) === "3d" ? "3d" : "2d"; } catch (e) { return "2d"; } })(),
  moteur: null, prete: true,   // true once the creatures in volume are finished
  possible: TEXTURE_MAX >= 2048 && typeof Phaser === "object" && "noModule" in document.createElement("script"),
  en3d(){ return this.mode === "3d" && !!this.moteur; },
  noter(){ try { localStorage.setItem(CLE_VUE, this.mode); } catch (e) {} },
  bouton(){
    const b = $("btnVue"); if (!b) return;
    b.hidden = !this.possible || !this.prete; b.textContent = this.mode === "3d" ? "2D" : "3D";
    b.setAttribute("aria-label", this.mode === "3d" ? "Voir le village en 2D" : "Voir le village en 3D");
  },
  async ouvrir(){
    const b = $("btnVue"); if (b) b.classList.add("attend");
    try {
      this.moteur = this.moteur || await import(new URL("js/jeu3d/monde3d.js", document.baseURI).href);
      if (this.mode === "3d") this.moteur.allumer();
    } catch (e) { console.warn("vue 3D", e); this.renoncer(); }
    if (b) b.classList.remove("attend");
  },
  // a house has another map in 3D (js/jeu/grand_batiment.js): it opens again, at its doormat
  refaire(){ const m = typeof JEU === "object" && JEU.scene.getScene("monde"), p = P(); if (m && p && m.archipel && ecranCourant === "monde") { p.lieu = "village"; return entrerMonde(); } if (!m || !p || !m.interieur || !GRANDS[m.interieur] || ecranCourant !== "monde") return; if (p.positions) delete p.positions[m.lieu]; entrerMonde(); },
  renoncer(){ if (this.mode !== "3d") return; this.panne = true; this.mode = "2d"; this.noter(); this.bouton(); if (this.moteur) this.moteur.eteindre(); if (typeof toast === "function") toast("La 3D ne marche pas ici : on reste en 2D.", 4000); this.refaire(); },
  changer(){
    this.mode = this.mode === "3d" ? "2d" : "3d"; this.panne = false; this.noter(); this.bouton(); this.refaire();
    if (this.mode === "3d") this.ouvrir(); else if (this.moteur) this.moteur.eteindre();
  }
};
document.addEventListener("vue3d-perdue", () => VUE.renoncer());
if ($("btnVue")) $("btnVue").addEventListener("click", () => VUE.changer());
VUE.bouton();
if (VUE.mode === "3d" && VUE.possible && VUE.prete) VUE.ouvrir();
