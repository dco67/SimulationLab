# SimulationLab — Expérimenter pour comprendre

**Cinquante expériences de simulation pour voir comment se comportent les méthodes statistiques.**

SimulationLab est un laboratoire pédagogique **R/Shiny**, en français. Il fabrique de nombreuses études artificielles dont la vérité est connue, applique les méthodes à chacune et compte combien de fois elles ont raison. Aucune connaissance en programmation n’est nécessaire pour l’utiliser.

- [Utiliser l’application en ligne](https://shiny.dcstats.org/SimulationLab/)
- [Consulter le manuel pédagogique](https://dcstats.org/SimulationLab/)

## Fonctionnalités

- cinquante expériences (MC01 à MC50) réparties en sept séries : tests t, comparaisons multiples, intervalles de confiance, bootstrap, puissance, arrêt opportuniste, confusion, fidélité, surajustement et plusieurs autres;
- un parcours guidé, qui demande une prédiction avant chaque simulation, et une exploration libre;
- des résultats comparés à des valeurs de référence (dossier `data/`);
- une graine facultative pour reproduire exactement une expérience.

## Exécuter l’application localement

```r
install.packages(c("shiny"))
shiny::runApp("SimulationLab")
```

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
