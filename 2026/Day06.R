# Input ----

input <-
  get_input("https://adventofcode.com/2026/day/6/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})()

# Partie 1 ----
library(igraph)

liens <-
  sapply(input, function(x){
    strsplit(x,"-")[[1]] |> 
      (\(.){
        data.frame(
          a = .[1],
          b = strsplit(.[2],",")[[1]]
        )
      })()
  }, simplify = F, USE.NAMES = F) |> 
  do.call("rbind", args = _)

g <-
  graph_from_data_frame(liens,
                        directed = FALSE)

solution1 <-
  closeness(g) |>  
  (\(.){names(.)[which(. == max(.))]})()

# Partie 2 ----

# On va chercher l'orientation de la grille qui fonctionne avec les repères
# Puis on aura les coordonnées relatives de "2026"
# On trouve déjà les 4 coins du graphe
coins <-
  V(g)$name[degree(g) == 2]
coin1 = coins[1]
# Distance minimale de chaque coin au premier coin
# afin d'identifier les deux coins "adjacents" 
coin23 <-
  distances(g, v = coin1, to = coins)[1, ] |> 
  (\(.){names(.)[which(. != 0 & . != max(.))]})()

# Quels chemins pour aller du premier coin à chacun des deux autres proches
bord1 <-
  shortest_paths(g, coin1, coin23[1])$vpath[[1]]
bord2 <-
  shortest_paths(g, coin1, coin23[2])$vpath[[1]]

# Pour chaque lumière, à quelle distance minimale de chaque bord est-elle ?
# On a sa position relative aux lampes du bord
coords <-
  data.frame(
    id = V(g)$name,
    d1  = apply(distances(g, v = V(g), to = bord1), 1, min),
    d2  = apply(distances(g, v = V(g), to = bord2), 1, min)
  )

# Pour les lampes 1, 2 et 3, on récupère leurs coordonnées
lampes <-
  merge(coords,
        data.frame(id = c("1", "2", "3"),
                   X  = c(47, 29, 56),
                   Y  = c(30, 59, 35)),
        by = "id")
cible <-
  as.matrix(lampes[, c("X", "Y")])

# La grille peut être tournée, donc il faut créer les 8 rotations
# C'est les 4 rotations * 2 symétries (verticale & horizontale)
symetries <-
  list(
    function(x){x},
    function(x){cbind(-x[,1], x[,2])},
    function(x){cbind(x[,1], -x[,2])},
    function(x){cbind(-x[,1], -x[,2])},
    function(x){cbind(x[,2], x[,1])},
    function(x){cbind(-x[,2], x[,1])},
    function(x){cbind(x[,2], -x[,1])},
    function(x){cbind(-x[,2], -x[,1])}
  )

for(S in symetries){
  # On fait la transformation pour les 3 lampes fixées
  matrice1 <-
    S(as.matrix(lampes[, c("d1", "d2")]))
  # Position de la lampe 1 par translation
  translation <-
    cible[1, ] - matrice1[1, ]
  # Si les lampes 2 et 3 tombent sur les coordonées de la transformée, alors c'est
  # la bonne transformation, et donc les coordonnées de toutes les lampes peuvent être
  # calculées.
  if((matrice1 + matrix(translation, nrow = nrow(matrice1), ncol = 2, byrow = T) - cible) |> 
     abs() |> 
     (\(.){max(.) == 0})()){
    # On applique la transformation à toutes les lampes pour avoir leurs coordonnées réelles
    res <-
      S(as.matrix(coords[, c("d1", "d2")])) +
      matrix(translation, nrow = nrow(coords), ncol = 2, byrow = T)
    break
  }
}

res <-
  data.frame(id = coords$id, x = res[, 1], y = res[, 2])

solution2 <-
  res[res$id == "2026", c("x","y")] |> 
  apply(1, paste, collapse = ",")

