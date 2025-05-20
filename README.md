# Projet GAS6

## Auteurs

Félix Martins-Ducasse 22201629
Yanis Mansouri 22218000


## Commandes a lancer

Compiler le projet :

```
dune clean && dune build
```
Lancer le projet avec un fichier d'entrée :

```
dune exec _build/default/main.exe nom  < path
```
où `nom` est le nom du fichier HTML qui sera créé et `path` le chemin vers le fichier d'entrée.


Nous avons majoritairement travaillé ensemble, soit en vocal à distance, soit en présentiel chez Félix.

Nous avons réalisé entièrement le sujet, à l’exception de certains cas isolés discutés sur le forum.

## Cas non traités :
Les alternances : `** texte * texte ** texte *`

Les cas non symétrique ou on termine par la triple étoile : `* ** texte ***` ou `** * texte ***`

La mise en gras, italique, couleur d’une partie d’un mot : `ex*em*ple`

## Choix pour certaines extensions :

### Les macros en général :

Nous avons mis en place une petite gestion de typo sur les macros. Si la macro n'est pas défini on cherche la macro la plus proche et on l'indique a l'utilisateur en calculant la distance de hamming par rapport aux macros définis. (voir fichier exemple `hamming`)

### Les macros paramétrées sont strictes :

Le nombre d’arguments doit être égal au nombre d’arguments dans sa définition.

Les arguments dans sa définition doivent être un sous-ensemble des entiers de 1 à n, où n est le nombre d’arguments.

Une utilisation d’une macro paramétrée avec le mauvais nombre d’arguments, ou une utilisation d’une macro classique avec des arguments, mène à une erreur.

### Les if :
Nous avons ajouté un else.

### Les boucles for :
Nous avons utilisé une Hashtbl pour les macros, permettant ainsi de remplacer temporairement une macro par la valeur de la variable itérative dans une boucle for si elles ont le même nom.
Après la boucle, la macro reprend sa valeur d’origine.

Si une range est vide, on ne lève pas d'erreur.

## Gestion d’erreur :
Nous avons implémenté une gestion d’erreurs indiquant la position de l’erreur lorsque l’exécution mène à une erreur.




## Fichiers de test :
dans le dossier exemples on vous propose 3 fichiers :
- test qui test chaque fonctionnalité.
- apresEnd qui traite le cas ou du texte est après le `\enddocument`
- macro qui traite le cas ou une macro paramétré est mal utilisé.














