Pour la syntaxe du language implémenté, voici la liste des fonctionnalités :

### Déclaration
Attention les noms de variables ne doivent contenir uniquement des lettres minuscules. Il est possible d'initialiser les variables au moment de leur déclaration mais ce n'est pas obligatoire.
- déclaration de variable entière avec `int mavariable = mavaleur;`, avec pour valeur n'importe quelle expression dont le résultat est un entier relatif.
ex : `int abc = a + 5;`
- déclaration de variable booléenne avec `bool mavariable = mavaleur;` avec pour valeur True et False, ou 0 et 1.
ex : `bool abc = True;`
- déclaration de liste entières avec `list(mataille) maliste;` avec mataille un entier naturel, on ne peut pas initialiser une taille de liste avec une variable.
ex : `liste(5) abc;`

### Affectation
On peut affecter une variable ou une case d'une liste avec une nouvelle valeur avec le signe `=`.
ex : `liste[1] = abdce;`

### Opérations arithmétiques
Les opérations supportées sont addition, soustraction, multiplication, division entière, modulo (avec %), le moins unaire, les parenthèses.

### Tests
Les tests supportés sont égalité `==`, non égalité `!=`, supérieur `>` et inférieur `<`.

### Entrée
On peut demander une variable à l'utilisateur avec `ask abc;`, la variable prendre instantanément la valeur donnée par l'utilisateur 

### Boucle while
La syntaxe pour une boucle while est : `while macondition {instructions};` et la boucle est répétée tant que macondition vaut 1 ou True.
ex : `while (i<n) {i=i+1;};`

### If
La syntaxe pour une condition if est la suivante :  `if (macondition) then {instructions} else {instructions};`
ex : `if (a==3) then {print(a);} else {print(b);};
Attention, il est obligatoire de mettre le else, même si les instructions sont vides
ex : `if (a==3) then {a = a+1} else {;};`

### Commentaires
On peut mettre des commentaires avec le signe `#`, toute la ligne après le `#` sera commentée

### Exemples
Voir eratosthène.p ou pgcd.p pour des exemples plus détaillés.

