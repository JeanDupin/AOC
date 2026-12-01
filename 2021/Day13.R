# Input ----

input <-
  get_input("https://adventofcode.com/2021/day/13/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})()

points <-
  input[seq_len(which(input == ""))-1] |> 
  strsplit(",") |> 
  sapply(\(x) data.frame(row = as.numeric(x[2])+1,
                         col = as.numeric(x[1])+1),
         simplify = FALSE) |> 
  do.call("rbind", args = _)

instructions <-
  input[(which(input == "")+1):length(input)]


# Partie 1 ----

matrice <-
  matrix(".", ncol = max(points$col),
         nrow = max(points$row))

matrice[as.matrix(points)] <- "#"

combiner_matrices <- function(mat1, mat2){
  (ifelse(mat1 == "#",1,0) + ifelse(mat2 == "#",1,0)) |> 
    (\(.){ifelse(. == 0,".","#")})()
}

instruction <-
  instructions[1]

if(grepl("y=",instruction)){
  id <-
    gsub("[^0-9]","",instruction) |>
    (\(.){as.numeric(.) + 1})()
  matrice <-
    combiner_matrices(matrice[seq_len(id-1),],
                      matrice[(id+1):nrow(matrice),][rev(seq_len(id-1)),])
} else {
  id <-
    gsub("[^0-9]","",instruction) |>
    (\(.){as.numeric(.) + 1})()
  matrice <-
    combiner_matrices(matrice[,seq_len(id-1)],
                      matrice[,(id+1):ncol(matrice)][,rev(seq_len(id-1))])
}

solution1 <-
  sum(matrice == "#")

# Partie 2 ----

for(i in seq_along(instructions)[-1]){
  
  instruction <-
    instructions[i]
  
  if(grepl("y=",instruction)){
    id <-
      gsub("[^0-9]","",instruction) |>
      (\(.){as.numeric(.) + 1})()
    matrice <-
      combiner_matrices(matrice[seq_len(id-1),],
                        matrice[(id+1):nrow(matrice),][rev(seq_len(id-1)),])
  } else {
    id <-
      gsub("[^0-9]","",instruction) |>
      (\(.){as.numeric(.) + 1})()
    matrice <-
      combiner_matrices(matrice[,seq_len(id-1)],
                        matrice[,(id+1):ncol(matrice)][,rev(seq_len(id-1))])
  }
  
  
}

solution2 <-
  matrice
