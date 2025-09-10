# TextToHTML

## Auteurs

Félix Martins-Ducasse
Yanis Mansouri

Projet universitaire ayant pour objectif de transformer du texte en fichier HTML en utilisant ocamllex et menhir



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




# SimpleText → HTML

## Description
SimpleText est un langage de mise en forme de texte inspiré de Markdown et LaTeX.  
Ce programme lit des fichiers SimpleText et génère un document HTML équivalent.

## Fonctionnalités principales
- **Titres et sous-titres**  
  - `#` pour un titre `<h1>`  
  - `##` pour un sous-titre `<h2>`  

- **Paragraphes**  
  Blocs de texte séparés par un ou plusieurs retours à la ligne.

- **Listes à puces**  
  Items commençant par `\item`.  

- **Mise en forme du texte**  
  - *Italique* → `<em>`  
  - **Gras** → `<strong>`  
  - [Liens hypertexte](URL) → `<a href="URL">`  
  - Texte en couleur : `\color{CODE}{texte}` → `<span style="color:#CODE">texte</span>`  

- **Items imbriqués et paragraphes multiples dans les listes**  

- **Macros utilisateur**  
  Définir des abréviations avec `\define{\nom}{texte}` et les réutiliser dans le document.

## Exemple SimpleText
```text
# Mon titre
Paragraphe avec du *texte en italique* et du **texte en gras**.

\item Premier item
\item {
  Item complexe avec plusieurs paragraphes.
  \item Sous-item
}

\define{\nom}{Mon texte}
```
### Résultat :
```HTML
<h1>Mon titre</h1>
<p>Paragraphe avec du <em>texte en italique</em> et du <strong>texte en gras</strong>.</p>
<ul>
  <li>Premier item</li>
  <li>
    Item complexe avec plusieurs paragraphes.
    <ul>
      <li>Sous-item</li>
    </ul>
  </li>
</ul>
```


### Les macros en général :

Nous avons mis en place une petite gestion de typo sur les macros. Si la macro n'est pas défini on cherche la macro la plus proche et on l'indique a l'utilisateur en calculant la distance de hamming par rapport aux macros définis. (voir fichier exemple `hamming`)

### Les macros paramétrées sont strictes :

Le nombre d’arguments doit être égal au nombre d’arguments dans sa définition.

Les arguments dans sa définition doivent être un sous-ensemble des entiers de 1 à n, où n est le nombre d’arguments.

Une utilisation d’une macro paramétrée avec le mauvais nombre d’arguments, ou une utilisation d’une macro classique avec des arguments, mène à une erreur.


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














