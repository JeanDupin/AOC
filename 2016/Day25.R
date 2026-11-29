# Input ----

input <-
  get_input("https://adventofcode.com/2016/day/25/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})()

# Partie 1 ----

solve <- function(a_init, max_signal = 50){
  registers <-
    list(a = a_init)
  signal <-
    vector("integer", 0)
  i = 1
  n = length(input)
  
  args <-
    function(.x){
      strsplit(input[.x], " ")[[1]]
    }
  
  get_val <- function(.x){
    if(.x %in% letters){
      v <- registers[[.x]]
      if(is.null(v)){0}else{v}
    } else {
      as.numeric(.x)
    }
  }
  
  while(i <= n){
    op <- args(i)[1]
    
    if(op == "cpy" && i + 5 <= n &&
       args(i + 1)[1] == "inc" && args(i + 2)[1] == "dec" &&
       args(i + 3)[1] == "jnz" && args(i + 4)[1] == "dec" && args(i + 5)[1] == "jnz"){
      y <- args(i)[2]; r <- args(i)[3]; x <- args(i + 1)[2]
      s1 <-
        as.numeric(args(i + 3)[3]) |> 
        suppressWarnings()
      w <- args(i + 4)[2]
      s2 <-
        as.numeric(args(i + 5)[3]) |> 
        suppressWarnings()
      if(args(i + 2)[2] == r && args(i + 3)[2] == r && i + 3 + s1 == i + 1 &&
         args(i + 5)[2] == w && i + 5 + s2 == i &&
         length(unique(c(x, r, w))) == 3 && get_val(w) > 0){
        registers[[x]] <- get_val(x) + get_val(y) * get_val(w)
        registers[[r]] <- 0
        registers[[w]] <- 0
        i <- i + 6
        next
      }
    }
    
    if(op == "inc" && i + 2 <= n &&
       args(i + 1)[1] == "dec" && args(i + 2)[1] == "jnz"){
      x <- args(i)[2]; y <- args(i + 1)[2]
      s <-
        as.numeric(args(i + 2)[3]) |> 
        suppressWarnings()
      if(args(i + 2)[2] == y && i + 2 + s == i && x != y && get_val(y) > 0){
        registers[[x]] <- get_val(x) + get_val(y)
        registers[[y]] <- 0
        i <- i + 3
        next
      }
    }
    
    if(op == "cpy" && i + 13 <= n &&
       args(i + 1)[1] == "jnz" && args(i + 2)[1] == "jnz" &&
       args(i + 3)[1] == "dec" && args(i + 4)[1] == "dec" &&
       args(i + 5)[1] == "jnz" && args(i + 6)[1] == "inc" &&
       args(i + 7)[1] == "jnz" && args(i + 8)[1] == "cpy" &&
       args(i + 9)[1] == "jnz" && args(i + 10)[1] == "jnz" &&
       args(i + 11)[1] == "dec" && args(i + 12)[1] == "dec" &&
       args(i + 13)[1] == "jnz"){
      k <-
        as.numeric(args(i)[2]) |> 
        suppressWarnings()
      c_reg <- args(i)[3]
      b <- args(i + 1)[2]
      x <- args(i + 6)[2]
      if(!is.na(k) && k >= 2 && k == floor(k) &&
         args(i + 1)[3] == "2" && all(args(i + 2) == c("jnz", "1", "6")) &&
         args(i + 3)[2] == b && args(i + 4)[2] == c_reg &&
         args(i + 5)[2] == c_reg && args(i + 5)[3] == "-4" &&
         all(args(i + 7) == c("jnz", "1", "-7")) &&
         args(i + 8)[2] == args(i)[2] && args(i + 8)[3] == b &&
         args(i + 9)[2] == c_reg && args(i + 9)[3] == "2" &&
         all(args(i + 10) == c("jnz", "1", "4")) &&
         args(i + 11)[2] == b && args(i + 12)[2] == c_reg &&
         all(args(i + 13) == c("jnz", "1", "-4")) &&
         length(unique(c(b, c_reg, x))) == 3){
        registers[[x]] <- get_val(x) + get_val(b) %/% k
        registers[[b]] <- get_val(b) %% k
        registers[[c_reg]] <- 0
        i <- i + 14
        next
      }
    }
    
    if(op == "cpy"){
      registers[[args(i)[3]]] <- get_val(args(i)[2])
      i <- i + 1
    } else if(op == "inc"){
      x <- args(i)[2]
      registers[[x]] <- get_val(x) + 1
      i <- i + 1
    } else if(op == "dec"){
      x <- args(i)[2]
      registers[[x]] <- get_val(x) - 1
      i <- i + 1
    } else if(op == "jnz"){
      s <- as.numeric(args(i)[3])
      if(get_val(args(i)[2]) != 0){i <- i + s}else{i <- i + 1}
    } else if(op == "out"){
      v <- get_val(args(i)[2])
      signal <- c(signal, v)
      if(v != 0 && v != 1){return(signal)}
      if(length(signal) >= max_signal){return(signal)}
      i <- i + 1
    } else {
      i <- i + 1
    }
  }
  signal
}

horloge <- function(signal){
  length(signal) >= 50 && all(signal == rep(c(0, 1), length.out = length(signal)))
}

solution1 <- NA
a <- 1
repeat {
  signal <- solve(a)
  if(horloge(signal)){
    solution1 <- a
    break
  }
  a <- a + 1
}


