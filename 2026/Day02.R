# Input ----

input <-
  get_input("https://adventofcode.com/2026/day/2/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})() |> 
  (\(.){strsplit(.,"")[[1]]})()

# Partie 1 ----

chaine <-
  c("r","o","y","g","b","v")

current = "r"
travel = 0

for(i in seq_along(input)){
    
  second <- input[i]

  if(which(chaine == current) < which(chaine == second)){
    travel <-
      travel + (which(chaine == second) - which(chaine == current))
  } else {
    travel <-
      travel + (which(chaine == second) + which(rev(chaine) == current) - 1)
  }
  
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
