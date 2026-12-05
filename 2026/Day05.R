# Input ----

input <-
  get_input("https://adventofcode.com/2026/day/5/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})() |> 
  (\(.){strsplit(.,"\\s+")[[1]]})()

# Partie 1 ----

microwave <- function(x, instr){
  
  init <- x
  
  if(grepl("\\[\\d+\\]",instr)){
    x <-
      paste(x,
            gsub("\\[|\\]","",instr),
            sep = "") |> 
      as.numeric()
  }
  if(grepl("\\[\\*\\d+\\]",instr)){
    y <-
      regmatches(instr,
                 gregexpr("\\d+",instr))[[1]] |> 
      as.numeric()
    x <- x * y
  }
  if(grepl("\\[/\\d+\\]",instr)){
    y <-
      regmatches(instr,
                 gregexpr("\\d+",instr))[[1]] |> 
      as.numeric()
    x <- floor(x / y)
  }
  if(grepl("\\[\\d+->\\d+\\]",instr)){
    y <-
      regmatches(instr,
                 gregexpr("\\d+",instr))[[1]] |> 
      as.numeric()
    x <- strsplit(as.character(x),"")[[1]]
    x[which(x == y[1])] <- y[2]
    x <-
      paste(x, collapse = "") |> 
      as.numeric()
  }
  if(grepl("\\[oct\\]",instr)){
    x <-
      as.octmode(x) |> 
      format() |> 
      as.numeric()
  }
  if(grepl("\\[bksp\\]",instr)){
    x <-
      strsplit(as.character(x),"")[[1]][-nchar(x)] |> 
      (\(.){ifelse(length(.) == 0, 0, as.numeric(.))})()
  }

  if(nchar(x) > 4){
    init
  } else {
    x
  }
  
}

solve <- function(i){
  expand.grid(rep(list(input),i)) |> 
    apply(1, \(x) setNames(x,NULL), simplify = F) |> 
    sapply(function(.x){
      
      Reduce(function(a,b) microwave(a,b),
             .x,
             init = 0)
      
    }, simplify = TRUE, USE.NAMES = F) |> 
    unique()
}

solution1 <-
  c(solve(1), solve(2), solve(3)) |> 
  unique() |> 
  sort() |> 
  sum()
  
# Partie 2 ----

bfs <- function(instr){
  visited <-
    vector(length = 1e4)
  visited[1] = TRUE
  queue = 0
  i = 1
  
  while(i <= length(queue)){
    q <- queue[i]
    i <- i + 1
    for(j in instr){
      res <- microwave(q, j)
      if(!visited[res + 1]){
        visited[res + 1] <- TRUE
        queue <- c(queue, res)
      }
    }
  }
  sum(which(visited) - 1)
}

solution2 <-
  bfs(input)
