# Mettre les jeux dans les magasins d'applications

Écrit le 28 décembre 2026, avant de s'engager. Rien n'est commencé, aucun compte n'est ouvert. Les règles changent : relire les pages officielles le jour où l'on décide.

## Ce qui marche déjà, sans magasin

Le site s'installe sur l'écran d'accueil et se joue sans réseau : `jeux/hors-ligne.html`. C'est gratuit, et chaque publication arrive tout de suite.

## Android (Google Play)

- **Comment** : une « Trusted Web Activity », une petite application qui ouvre notre site en plein écran. Les outils (Bubblewrap, PWABuilder) la fabriquent depuis `jeux/app.webmanifest`. Il faut prouver que le site est à nous, avec un fichier `/.well-known/assetlinks.json`. [Guide de Chrome](https://developer.chrome.com/docs/android/trusted-web-activity/quick-start).
- **Compte** : 25 dollars, une seule fois, d'après des guides de développeurs ; la page de Google n'a pas pu être lue d'ici.
- **Délai** : un compte personnel neuf doit d'abord faire essayer l'application par 12 personnes pendant 14 jours de suite. [Aide de Google](https://support.google.com/googleplay/android-developer/answer/14151465).
- **Enfants** : ne jamais envoyer l'identifiant publicitaire ni d'autres identifiants de l'appareil. [Règles « Familles »](https://support.google.com/googleplay/android-developer/answer/11043825).

## iPad et iPhone (App Store)

- **Compte** : 99 dollars par an. [Page d'Apple](https://developer.apple.com/support/compare-memberships).
- **Un site emballé ne suffit pas** : la règle 4.2 demande plus qu'un site remis dans une application. Le jeu sans réseau aide ; un refus reste possible. [Règles d'Apple](https://developer.apple.com/app-store/review/guidelines/).
- **Enfants** : pas de mesure d'audience ni de publicité par d'autres sociétés, sauf rares cas ; une « porte des parents » avant les liens qui sortent et les achats (même page, 1.3 et 5.1.4 : lues par résumé, à relire mot à mot).

## Ce qui bloquerait aujourd'hui

1. **La mesure d'audience** (Google Analytics, `mesure.js`) est posée sur toutes les pages, jeux compris. À retirer des pages d'enfants avant tout dépôt. Sur le site aussi, la question se pose. À l'auteur de décider.
2. **Les liens qui sortent** (vidéos, sources, boutiques) : à mettre derrière la porte des parents.
3. **Une page de confidentialité** à écrire. Elle sera simple : tout reste sur l'appareil.

## Des parents abonnés

Tant que tout reste sur l'appareil, il n'y a ni compte ni donnée à garder. Des abonnés, des idées envoyées, des votes demandent un serveur. Alors :

- en France, l'accord d'un parent est nécessaire avant 15 ans quand le service repose sur le consentement ([CNIL](https://www.cnil.fr/fr/recommandation-4-rechercher-le-consentement-dun-parent-pour-les-mineurs-de-moins-de-15-ans)) ; l'âge change selon les pays, celui du Luxembourg est à vérifier ;
- le parent relit et envoie, jamais l'enfant seul ; ni nom, ni âge exact, ni voix, ni photo ;
- un abonnement vendu dans l'application passe en principe par le magasin, qui prend une part : à chiffrer le moment venu.

## Conseil

1. Se servir quelques semaines du site installé, sur la vraie tablette.
2. Décider pour la mesure d'audience.
3. Android d'abord : moins cher, plus simple, même code.
4. Apple ensuite, si des familles le demandent.
