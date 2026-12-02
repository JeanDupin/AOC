# Input ----

input <-
  get_input("https://adventofcode.com/2026/day/2/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})() |> 
  (\(.){strsplit(.,"")[[1]]})()

# Partie 1 ----

chemin <-
  strsplit("roygbvroygbv","")[[1]]

current = "r"
travel = 0

for(i in seq_along(input)){
  
  second <- input[i]
  
  travel <-
    which(chemin == second) |> 
    (\(.){.[. > which(chemin == current)[1]][1]})() |> 
    (\(.){. - which(chemin == current)[1]})() |> 
    (\(.){travel + .})()
  
  current <- second
  
  i = i + 1
}


solution1 <-
  travel

# Partie 2 ----

chaine <-
  factor(input,
         levels = c("r","v","b","g","y","o"))

solution2 <-
  (pmax(table(sort(chaine))-c(0,rep(1,5)),0)*6) |> 
  (\(.){sum(.) + 5*(length(which(. != 0))-1) - length(which(. == 0))})()
