# Input ----

input <-
  get_input("https://adventofcode.com/2026/day/7/input") |> 
  (\(.){strsplit(.,"\\n")[[1]]})()

# Partie 1 ----

parse_input <- function(instr,xy = "X"){
  # Is At instruction
  if(grepl("is at",instr)){
    if(xy == "X"){
      valeur <-
        regmatches(instr,
                   gregexpr("\\d+",instr))[[1]][1] |> 
        as.numeric()
      
      lettre <-
        regmatches(instr,
                   gregexpr("^[A-Z]+",instr))[[1]]
      
      res[[lettre]] <<-
        list(
          coefficients = setNames(c(1), lettre),
          valeurs = setNames(c(valeur), lettre)
          
        )
    } else {
      valeur <-
        regmatches(instr,
                   gregexpr("\\d+",instr))[[1]][2] |> 
        as.numeric()
      
      lettre <-
        regmatches(instr,
                   gregexpr("^[A-Z]+",instr))[[1]]
      
      res[[lettre]] <<-
        list(
          coefficients = setNames(c(1), lettre),
          valeurs = setNames(c(valeur), lettre)
        )
    }
  }
  # From instruction
  if(grepl("from",instr)){
    if(xy == "X"){
      lettres <-
        regmatches(instr,
                   gregexpr("[A-Z]+",instr))[[1]]
      
      valeur <-
        regmatches(instr,
                   gregexpr(".\\d+",instr))[[1]][1] |> 
        as.numeric()
      
      res[[lettres[1]]] <<-
        list(
          coefficients = setNames(c(1,-1), lettres),
          valeurs = setNames(c(valeur), lettres[1])
        )
    } else {
      lettres <-
        regmatches(instr,
                   gregexpr("[A-Z]+",instr))[[1]]
      
      valeur <-
        regmatches(instr,
                   gregexpr(".\\d+",instr))[[1]][2] |> 
        as.numeric()
      
      res[[lettres[1]]] <<-
        list(
          coefficients = setNames(c(1,-1), lettres),
          valeurs = setNames(c(valeur), lettres[1])
        )
    }
  }
  # Between instruction
  if(grepl("between",instr)){
    lettres <-
      regmatches(instr,
                 gregexpr("[A-Z]+",instr))[[1]]
    
    res[[lettres[1]]] <<-
      list(
        coefficients = setNames(c(2,-1,-1), lettres),
        valeurs = setNames(c(0), lettres[1])
      )
  }
}


# Pour X
res <-
  vector("list",0)

instructions <- input[grepl("^SHOVEL ", input)][1]

while(length(instructions) > 0){
  next_instructions <-
    regmatches(instructions[1],
               gregexpr("[A-Z]+",instructions[1]))[[1]][-1]
  
  parse_input(instructions[1], "X")
  
  if(length(next_instructions) == 0){
    instructions <- instructions[-1]
  } else {
    next_instructions <-
      sapply(paste0("^", next_instructions, " "),
             \(x) input[grepl(x, input)], simplify = T, USE.NAMES = F)
    
    instructions <-
      c(instructions[-1],
        next_instructions)
  }
  
}

lettres <-
  names(res) |> 
  sort()

res <-
  res[lettres]

A <-
  sapply(res, function(.x){
    temp <- .x$coefficients[lettres]
    temp[is.na(temp)] <- 0
    setNames(temp, lettres)
  }, simplify = F)

b <-
  sapply(res, \(x) x[["valeurs"]], simplify = T) |> 
  setNames(lettres)

A <-
  matrix(unlist(A),
         nrow = length(A),
         byrow = T)

coord_X <-
  solve(A,b) |>
  setNames(lettres) |> 
  (\(.){.[["SHOVEL"]]})()

# Pour Y
res <-
  vector("list",0)

instructions <- input[grepl("^SHOVEL ", input)]

while(length(instructions) > 0){
  next_instructions <-
    regmatches(instructions[1],
               gregexpr("[A-Z]+",instructions[1]))[[1]][-1]
  
  parse_input(instructions[1], "Y")
  
  if(length(next_instructions) == 0){
    instructions <- instructions[-1]
  } else {
    next_instructions <-
      sapply(paste0("^", next_instructions, " "),
             \(x) input[grepl(x, input)], simplify = T, USE.NAMES = F)
    
    instructions <-
      c(instructions[-1],
        next_instructions)
  }
  
}

lettres <-
  names(res) |> 
  sort()

res <-
  res[lettres]

A <-
  sapply(res, function(.x){
    temp <- .x$coefficients[lettres]
    temp[is.na(temp)] <- 0
    setNames(temp, lettres)
  }, simplify = F)

b <-
  sapply(res, \(x) x[["valeurs"]], simplify = T) |> 
  setNames(lettres)

A <-
  matrix(unlist(A),
         nrow = length(A),
         byrow = T)

coord_Y <-
  solve(A,b) |>
  setNames(lettres) |> 
  (\(.){.[["SHOVEL"]]})()
  

solution1 <-
  paste(coord_X, coord_Y,
        sep = ",")

# Partie 2 ----

