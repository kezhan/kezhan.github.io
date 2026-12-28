/* Couper le son : un bouton pour l'enfant, sur l'accueil, au village, dans les combats, les maisons et les lieux.
   Il coupe tout, la voix, les musiques et les bruits, et s'en souvient sur cet appareil. Toucher un haut-parleur
   (« Écouter », « Réécouter ») remet le son : qui demande à entendre entend. Les musiques seules se règlent
   toujours dans le coin des parents (js/parents.js). Contrôle : node outils-jeux/voix.js academia */
const SON = {
  cle: "academia.muet", bouton: null,
  lire(){ try { return localStorage.getItem(this.cle) === "1"; } catch (e) { return false; } },
  couper(oui){
    voixCoupee = oui;
    try { localStorage.setItem(this.cle, oui ? "1" : "0"); } catch (e) {}
    if (oui) taire();
    document.dispatchEvent(new CustomEvent("son", {detail: !oui}));      // js/sons.js: the output closes or opens
    this.dessiner();
  },
  dessiner(){
    const b = this.bouton; if (!b) return;
    b.setAttribute("aria-label", voixCoupee ? "Remettre le son" : "Couper le son"); b.classList.toggle("coupe", voixCoupee);
    b.innerHTML = '<svg viewBox="0 0 24 24" aria-hidden="true"><path class="plein" d="M4 9.5h3.500L12 5.500v13l-4.500-4H4z"/>'
      + (voixCoupee ? '<path class="croix" d="M16 9.500l5 5M21 9.500l-5 5"/>' : '<path d="M15.500 9a4 4 0 0 1 0 6M18 6.500a7.600 7.600 0 0 1 0 11"/>') + "</svg>";
  },
  // one button, which follows the screens: in the header of a place, beside its cross; else in a free corner
  placer(id){
    const b = this.bouton, s = $(id), tete = s && s.querySelector(".jardin-tete"), croix = tete && tete.querySelector(".fermer");
    b.dataset.ou = id; b.hidden = !!s && s.classList.contains("voile");      // over a veil (bag, shop, parents) it would hide a cross
    if (croix) tete.insertBefore(b, croix); else if (b.parentNode !== document.body) document.body.append(b);
  },
  naitre(){
    const b = this.bouton = el("button", "rond bouton-son"); b.type = "button";
    b.addEventListener("click", () => { this.couper(!voixCoupee); sfx.tap(); });
    voixCoupee = this.lire(); this.dessiner(); this.placer(typeof ecranCourant === "string" && ecranCourant || "accueil");
    document.addEventListener("ecran", e => this.placer(e.detail));
    document.addEventListener("click", e => {
      const h = voixCoupee && e.target.closest && e.target.closest("button");
      if (h && /^(ré)?écouter/i.test(h.getAttribute("aria-label") || "")) this.couper(false);
    }, true);
  }
};
SON.naitre();
