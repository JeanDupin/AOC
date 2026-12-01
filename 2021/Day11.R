# Input ----

input <-
  get_input("https://adventofcode.com/2021/day/11/input") |> 
  (\(.){strsplit(.,"\\n")[[1]]})()

# Partie 1 ----


matrice <-
  strsplit(input,"") |> 
  unlist() |> 
  as.numeric() |> 
  matrix(nrow = length(input), byrow = T)


incrementer_voisinage <- function(mat, i, j){
  lignes   <- max(1, i-1):min(nrow(mat), i+1)
  colonnes <- max(1, j-1):min(ncol(mat), j+1)
  
  idx <- as.matrix(expand.grid(ligne = lignes, colonne = colonnes))
  idx <- idx[idx[, 1] != i | idx[, 2] != j, , drop = FALSE]
  
  mat[idx] <- mat[idx] + 1
  mat
}


make_turn <- function(mat, score){
  
  mat <- mat + 1
  
  # Si pas de 9
  if(all(mat <= 9)){
    return(list(mat, score))
  }
  
  memoire = vector("character")
  # S'il y a des cases à plus de 9 & que ceux qui n'ont pas encore flasher le doivent.
  while(any(mat > 9)){
    res <- flash(mat = mat, memoire = memoire)
    res
    mat <- res[[1]]
    memoire <- res[[2]]
  }
  
  # Nombre de 0 = nombre de flash
  return(list(mat, score + sum(mat == 0))) 
}

flash <- function(mat, memoire){
  
  # Première case qui doit flasher et qui n'a pas encore flashé
  cases <-
    which(mat > 9, arr.ind = T) |> 
    (\(.){
      .[apply(.,1,paste,collapse = ";") %notin% memoire,]
    })() |> 
    (\(.){if(length(.) > 2) .[1,] else .})()
  
  # On remet tout ce qui a flashé à 0 si plus aucun nouveau flash
  if(length(cases) == 0){
    mat[which(mat > 9, arr.ind = T)] <- 0
    return(list(mat, memoire))
  }
  
  # Sinon on ajoute à la mémoire celle qui flash et on rajoute 1 aux cases adjacentes
  memoire <-
    append(memoire, paste(cases, collapse = ";"))
  
  mat <- incrementer_voisinage(mat = mat, cases[["row"]], cases[["col"]])
  
  return(list(mat,memoire))
  
}

score = 0

for(i in seq_len(100)){
  res <- make_turn(matrice, score)
  matrice <- res[[1]]
  score <- res[[2]]
}



solution1 <-
  score

# Partie 2 ----

matrice <-
  strsplit(input,"") |> 
  unlist() |> 
  as.numeric() |> 
  matrix(nrow = length(input), byrow = T)

score = 0
repeat{
  score = score + 1
  matrice <- make_turn(matrice, 0)[[1]]
  if(all(matrice == 0)) break
}

solution2 <-
  score
