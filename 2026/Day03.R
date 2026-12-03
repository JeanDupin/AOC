# Input ----

input <-
  get_input("https://adventofcode.com/2026/day/3/input") |> 
  (\(.){strsplit(.,"\\n")[[1]]})()

# Partie 1 ----

# Force brute : pour chaque coin, on crée tous les carrés possibles
# et on compte ceux qui existent.
matrice <-
  matrix(unlist(strsplit(input,"")),
         nrow = length(input),
         byrow = T)

coins <-
  which(matrice == "#", arr.ind = T) |> 
  (\(.){.[.[,1] != nrow(matrice) & .[,2] != ncol(matrice),]})()

score = 0
for(i in seq_len(nrow(coins))) {
  
  indices <-
    coins[i,]
  
  for(j in seq_along((max(indices)+1):nrow(matrice))){
    carre <-
      list(
        x1 = indices[["row"]], y1 = indices[["col"]],
        x2 = indices[["row"]] + j, y2 = indices[["col"]],
        x3 = indices[["row"]], y3 = indices[["col"]] + j,
        x4 = indices[["row"]] + j, y4 = indices[["col"]] + j
      )
    
    res <-
      matrice[carre[["x1"]], carre[["y1"]]] == "#" &&
      matrice[carre[["x2"]], carre[["y2"]]] == "#" &&
      matrice[carre[["x3"]], carre[["y3"]]] == "#" &&
      matrice[carre[["x4"]], carre[["y4"]]] == "#"
    score = score + res
  }
}


solution1 <-
  score


# Partie 2 ----

# On utilise la propriété des diagonales d'un carré pour ne pas vérifier que chaque
# combinaison de 4 points est un carré, c-à-d :
# - Diagonales ont le même milieu
# - Diagonales de même taille
# - Diagonales perpendiculaires
# 
# On va donc créer tous les segments possibles, et on vérifie ces 3 propriétés

# On récupère tous les points
points <-
  which(matrice == "#", arr.ind = TRUE)

# On crée tous les couples (i,j) sans devoir le faire dans les 2 sens
# C-à-d que on n'a besoin que de faire (1,3) et pas (3,1)
i <-
  rep(seq_len(nrow(points) - 1),
      rev(seq_len(nrow(points)-1)))
j <-
  i + sequence(rev(seq_len(nrow(points)-1)))

# Calcul du centre et des tailles des diagonales
# milieu = (milieu_x ; milieu_y) / 2 / Ici, même milieu si même somme
# diagonale = (diag_x, diag_y), avec longueur dia_x^2 + diag_y^2
milieu_x = points[i, 1] + points[j, 1]
milieu_y = points[i, 2] + points[j, 2]
diag_x = points[i, 1] - points[j, 1]
diag_y = points[i, 2] - points[j, 2]

# On regroupe les paires de diagonales dans un premier temps
# par leur milieu et leur taille
# Permet de faire les calculs par groupe ensuite comme deux diagonales
# qui n'ont pas le même milieu et pas la même taille ne sont pas celles d'un carré
paires <-
  paste(milieu_x, milieu_y,
        diag_x * diag_x + diag_y * diag_y,
        sep = ";")
paires <-
  split(seq_along(i),
        paires)

# Maintenant dans chaque groupe, on regarde si les diagonales sont perpendiculaires
# Si c'est le cas, alors carré + 1
# On fait le produit scalaire pour tester la perpendiculaire des diagonales, qui doit être 0
# Par groupe, on fait que les couples une fois, avec double for et début d'indice à
# seq_len(a)-1
score = 0
for(a in paires){
  
  if(length(a) < 2){next}
  
  grp_x <-
    diag_x[a]
  grp_y <-
    diag_y[a]
  for(b in seq_len(length(a) - 1)){
    score <-
      score +
      sum(grp_x[b] * grp_x[(b + 1):length(a)] +
            grp_y[b] * grp_y[(b + 1):length(a)] == 0)
  }
}

solution2 <-
  score
