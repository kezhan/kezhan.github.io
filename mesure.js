// Google Analytics 4 (propriété « Blog de Kezhan SHI - GA4 »), posé sur chaque page au déploiement
// par .github/ajouter_mesure.py : les dépôts qui publient ici n'ont rien à ajouter.
// L'identifiant est ici, et seulement ici ; vide, rien ne se charge.
(function () {
  var ID = "G-PWL6YGR2BJ";
  if (!ID || location.protocol === "file:") return;
  var s = document.createElement("script");
  s.async = true;
  s.src = "https://www.googletagmanager.com/gtag/js?id=" + ID;
  document.head.appendChild(s);
  window.dataLayer = window.dataLayer || [];
  window.gtag = function () { dataLayer.push(arguments); };
  gtag("js", new Date());
  gtag("config", ID, { anonymize_ip: true });
})();
