/* Académia : pendant un dialogue (js/dialogue.js), la caméra remonte le héros au-dessus de la boîte, qui le cachait
   quand il était en bas de l'écran (ticket du graphisme, relevé du 19/11/2026, point 4). Au village et sur l'île, elle
   le suit un peu plus bas que lui ; dans une salle ou un quartier, la vue fixe glisse vers le haut. Au bord bas d'une
   carte, elle descend au-delà de la carte juste ce qu'il faut : ce qui en sort reste sous la boîte, sur une bande de la
   couleur de la dernière rangée de la carte (jamais le fond sombre du jeu). Le dialogue fermé, la vue revient doucement.
   Pendant un grand moment du village (la caméra montre une maison, l'Arbre-Monde qui reverdit), elle ne touche à rien.
   Tenu par la scène Monde (js/jeu/monde.js, update). */
const MARGE_DIALOGUE = 12;   // CSS pixels between the hero's feet and the top of the box

class CameraDialogue {
  constructor(scene){
    this.s = scene;
    this.decalage = 0;   // in a room: how far down the view is, in world pixels
    this.etendu = false;   // in a village: the camera's bounds go below the map
  }
  // how far down (world pixels) the view must go for the hero's feet to stand above the open box; 0 when they do
  voulu(){
    const s = this.s, d = $("dialogue"), h = s.heros, c = s.cameras.main;
    if (ecranCourant !== "monde" || !d || d.hidden || s.moment || !h || !h.active) return 0;
    const b = d.getBoundingClientRect();
    if (!b.height) return 0;
    const k = c.zoom / RATIO, vue = c.height / c.zoom, S = s.carte.salle;
    // the top of the view at rest: the room held still, or the hero followed (within the map)
    const haut = S ? c.worldView.y - this.decalage
      : Math.max(0, Math.min(h.y - (h.dy - 8) - vue / 2, HAUT * CASE - vue));
    return Math.max(0, h.y - haut - (b.top - MARGE_DIALOGUE) / k);
  }
  update(){
    const s = this.s, c = s.cameras.main, S = s.carte.salle, cible = this.voulu();
    if (S) {   // a room or a quarter: the still view glides down, the room up
      if (!cible && !this.decalage) return;
      this.decalage = Math.abs(cible - this.decalage) < .5 ? cible : this.decalage + (cible - this.decalage) * .2;
      if (this.decalage) c.removeBounds(); else c.setBounds(0, 0, LARG * CASE, HAUT * CASE);
      c.centerOn((S.x + S.w / 2) * CASE, (S.y + S.h / 2) * CASE + this.decalage);
      return;
    }
    const base = s.heros.dy - 8;   // centred on the hero's tile (Monde.suivreHeros)
    if (c._follow !== s.heros || (!cible && !this.etendu && c.followOffset.y === base)) return;   // a moment holds the camera, or nothing to do
    c.followOffset.y = base - cible;   // followed lower than the hero: he stands higher on the screen
    // the bounds go down as far as the view will; the dialogue closed, they come back up a fifth of the way each frame,
    // the view with them (never a jump)
    const H = HAUT * CASE, vue = c.height / c.zoom, haut = Math.max(0, Math.min(s.heros.y - (s.heros.dy - 8) - vue / 2, H - vue));
    const bas = cible ? Math.max(H, c.worldView.bottom, haut + cible + vue) : c.worldView.bottom - (c.worldView.bottom - H) * .2;
    const bord = cible ? Math.ceil(bas) : Math.floor(bas);   // whole pixels, always toward the map when coming back
    if (bord > H) this.bande();
    c.setBounds(0, 0, LARG * CASE, Math.max(H, bord));
    this.etendu = bord > H;
  }
  // under the map, once, a band the median colour of its last row as the screen shows it (read from the screen the
  // first time the view goes below the map; a grass green until then)
  bande(){
    if (this.sous) return;
    const s = this.s, c = s.cameras.main, H = HAUT * CASE, r = s.game.renderer;
    this.sous = s.add.rectangle(0, H, LARG * CASE, H, 0x4F9A52).setOrigin(0).setDepth(.5);
    const y = Math.floor((H - .5 - c.worldView.y) * c.zoom);   // the map's last row on the canvas, the view still at rest
    if (!r || !r.snapshotArea || y < 0 || y >= s.scale.height) return;
    r.snapshotArea(0, y, Math.floor(s.scale.width), 1, img => {
      if (!this.sous || !this.sous.active || !img || !img.width) return;
      const t = document.createElement("canvas"); t.width = img.width; t.height = 1;
      const g = t.getContext("2d"); g.drawImage(img, 0, 0);
      const d = g.getImageData(0, 0, img.width, 1).data, mediane = k => { const v = []; for (let i = k; i < d.length; i += 4) v.push(d[i]); v.sort((a, b) => a - b); return v[v.length >> 1]; };
      this.sous.setFillStyle((mediane(0) << 16) | (mediane(1) << 8) | mediane(2));
    });
  }
}
