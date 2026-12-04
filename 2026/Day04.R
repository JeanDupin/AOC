# Input ----

input <-
  get_input("https://adventofcode.com/2026/day/4/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})()

# Partie 1 ----

solve <- function(mot){
  caracteres <-
    strsplit(mot, "")[[1]]
  id <-
    (which(caracteres != "?") - 1)
  
  if(length(id) == 0){
    return(1)
  }   
  
  groupes <-
    split(id, caracteres[id + 1])
  
  i = 1
  repeat {
    res <-
      lapply(groupes, \(x) unique(x %% i)) |> 
      unlist()
    
    if(!any(duplicated(res))){
      return(i)
    }
    
    i = i + 1
    if(i > length(caracteres)){
      return(Inf)
    }
  }
}

solution1 <-
  sapply(input, solve, simplify = T) |>
  sum()

# Partie 2 ----

solution2 <-
  solve(paste(input, collapse = ""))

