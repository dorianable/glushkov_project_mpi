# Projet sur l'algorithme de Glushkov

## Comment utiliser le programme

Dans le terminal :

1. <ins>Accéder au répertoire</ins> où se trouve le fichier *glushkov.ml* via la commande `cd` par exemple (si nécessaire)

2. <ins>Compiler le fichier</ins> :
`ocamlc -o mygrep glushkov.ml`


3. <ins>Exécuter le fichier</ins> :

    - Sans fichier source : `./mygrep "[REGEX]"` 

    - Avec fichier source : `./mygrep "[REGEX]" <NOM_FICHIER.txt>`

    
    *Fichier source* : fichier texte contenant des expressions dont le programme testera l'appartenance au langage dénoté (1 expression = 1 ligne)
    <br><br>*(cf. plus bas, pour le formattage regex)*

<br>

4. <ins>Utilisation (s'il n'y a pas de fichier source)</ins> : Entrer un mot dans le terminal, et le programme dira si ce mot appartient au langage dénoté par la regex


5. <ins>Arrêt</ins> : Écrire `exit`


<br>
<br>
<br>

## Formattage regex

- Notation **postfixe**
- Symboles :
    - @ : Concaténation
    - | : Réunion
    - \* : Étoile de Kleene

<br> *Par exemple, `"bab@a|*@"` correspond à l'expression régulière `b(ab|a)*`*
