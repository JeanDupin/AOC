# Input ----

input <-
  get_input("https://adventofcode.com/2026/day/1/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})() |> 
  as.numeric()

# Partie 1 ----

solution1 <-
  table(input) |> 
  sort() |> 
  tail(3) |> 
  names() |> 
  as.numeric() |> 
  prod()

# Partie 2 ----
  
solution2 <-
  table(input) |> 
  sort() |> 
  head(3) |> 
  names() |> 
  as.numeric() |> 
  prod()
  