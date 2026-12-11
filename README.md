# Projet sur l'algorithme de Glushkov

### Comment utiliser le programme

Dans le terminal :

1. <ins>Compiler le fichier</ins> :
`ocamlc -o mygrep glushkov.ml`

2. <ins>Exécuter le fichier</ins> :
`./mygrep "[REGEX]" <NOM_FICHIER.txt>` (le *.txt* est optionnel) <br>
À savoir que le regex doit être écrit en notation **postfixe** <br>
*Exemple : taper `./mygrep "bab@a|*@"` pour traiter l'expression régulière `b(ab|a)*`*

3. <ins>Utilisation sans fichier texte</ins> : Entrez un mot dans le terminal, et le programme vous dira si ce mot appartient au langage dénoté par le regex

4. <ins>Arrêt</ins> : Taper `exit`
