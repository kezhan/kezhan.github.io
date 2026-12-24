// Le studio de dessin animé : le lecteur d'animation. Il ne dessine rien : il dit quelle image montrer, et quand.
// L'image à l'écran se calcule depuis l'horloge (requestAnimationFrame), jamais en comptant les rappels :
// à 12 images par seconde, la 12e image arrive bien au bout d'une seconde, même si l'écran rame.
//   var L = new Lecteur({ n: 8, ips: 12, boucle: true, surImage: function (i) {…}, surPassage: function (i) {…}, surFin: function () {…} });
//   L.lire(); L.pause(); L.aller(3); L.cadence(24); L.longueur(12);
// surPassage est appelé pour chaque image franchie, même si l'écran en a sauté (pour caler les bruitages).
// Sans navigateur (node), on lui donne sa propre horloge : { raf, caf }.
(function (racine) {
  'use strict';
  function Lecteur(o) {
    this.n = Math.max(1, o.n | 0); this.ips = o.ips || 12; this.boucle = o.boucle !== false;
    this.surImage = o.surImage || function () {}; this.surPassage = o.surPassage || null; this.surFin = o.surFin || null; this.surEtat = o.surEtat || null;
    this.raf = o.raf || function (f) { return racine.requestAnimationFrame(f); };
    this.caf = o.caf || function (id) { racine.cancelAnimationFrame(id); };
    this.i = 0; this.joue = false; this.tours = 0; this._id = 0; this._t0 = null; this._base = 0; this._vu = 0;
  }
  Lecteur.prototype = {
    lire: function () {
      if (this.joue) return;
      if (!this.boucle && this.i >= this.n - 1) this.i = 0;
      this.joue = true; this._t0 = null; this._base = this.i; this._vu = 0; this.tours = 0;
      if (this.surPassage) this.surPassage(this.i);
      this.surImage(this.i);
      if (this.surEtat) this.surEtat(true);
      this._boucle();
    },
    _boucle: function () { var moi = this; this._id = this.raf(function (t) { moi._pas(t); }); },
    _pas: function (t) {
      if (!this.joue) return;
      if (this._t0 === null) this._t0 = t;
      var k = Math.floor((t - this._t0) * this.ips / 1000 + 1e-7), j, abs;
      for (j = this._vu + 1; j <= k; j++) {
        abs = this._base + j;
        if (!this.boucle && abs >= this.n - 1) { this._vu = j; this.i = this.n - 1; if (this.surPassage) this.surPassage(this.i); this.surImage(this.i); this._fin(); return; }
        if (this.surPassage) this.surPassage(abs % this.n);
      }
      if (k > this._vu) { this._vu = k; abs = this._base + k; this.tours = Math.floor(abs / this.n); this.i = abs % this.n; this.surImage(this.i); }
      this._boucle();
    },
    _fin: function () { this.joue = false; if (this.surEtat) this.surEtat(false); if (this.surFin) this.surFin(); },
    pause: function () { if (!this.joue) return; this.joue = false; this.caf(this._id); if (this.surEtat) this.surEtat(false); },
    aller: function (i) { this.i = ((i % this.n) + this.n) % this.n; if (this.joue) { this._t0 = null; this._base = this.i; this._vu = 0; } this.surImage(this.i); },
    cadence: function (ips) { this.ips = ips; if (this.joue) { this._t0 = null; this._base = this.i; this._vu = 0; } },
    longueur: function (n) { var p = this.i / this.n; this.n = Math.max(1, n | 0); this.i = Math.min(this.n - 1, Math.round(p * this.n)); if (this.joue) { this._t0 = null; this._base = this.i; this._vu = 0; } this.surImage(this.i); }
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = Lecteur; else racine.Lecteur = Lecteur;
})(typeof window !== 'undefined' ? window : this);
