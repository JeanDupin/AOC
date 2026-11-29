# Input ----

input <-
  get_input("https://adventofcode.com/2016/day/23/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})()

# Partie 1 ----

registers <-
  list(a = 7, b = 0, c = 0, d = 0)

i = 1
while(i <= length(input)){
  if(grepl("^cpy",input[i])){
    y <- strsplit(input[i]," ")[[1]][3]
    x <- strsplit(input[i]," ")[[1]][2]
    if(x %in% letters){
      registers[[y]] <- registers[[x]]
    } else {
      registers[[y]] <- as.numeric(x)
    }
    i = i + 1
  } else if(grepl("^inc",input[i])){
    x <- strsplit(input[i]," ")[[1]][2]
    registers[[x]] <- registers[[x]] + 1
    i = i + 1
  } else if(grepl("^dec",input[i])){
    x <- strsplit(input[i]," ")[[1]][2]
    registers[[x]] <- registers[[x]] - 1
    i = i + 1
  } else if(grepl("^tgl",input[i])){
    x <- strsplit(input[i]," ")[[1]][2]
    x <- ifelse(x %in% letters, registers[[x]], as.numeric(x))
    j <- i + x
    if(j >= 1 && j <= length(input)){
      op <- strsplit(input[j]," ")[[1]][1]
      if(op == "inc"){
        input[j] <- paste("dec", strsplit(input[j]," ")[[1]][2])
      } else if(op == "dec"){
        input[j] <- paste("inc", strsplit(input[j]," ")[[1]][2])
      } else if(op == "tgl"){
        input[j] <- paste("inc", strsplit(input[j]," ")[[1]][2])
      } else if(op == "cpy"){
        input[j] <- paste("jnz", paste(strsplit(input[j]," ")[[1]][2:3], collapse = " "))
      } else if(op == "jnz"){
        input[j] <- paste("cpy", paste(strsplit(input[j]," ")[[1]][2:3], collapse = " "))
      }
    }
    i = i + 1
  } else if(grepl("^jnz",input[i])){
    y <- strsplit(input[i]," ")[[1]][3]
    y <- ifelse(y %in% letters, registers[[y]], as.numeric(y))
    x <- strsplit(input[i]," ")[[1]][2]
    x <- ifelse(x %in% letters, registers[[x]], as.numeric(x))
    if(x == 0){
      i = i + 1
    } else {
      i = i + y
    }
  }
}

solution1 <-
  registers[["a"]]

# Partie 2 ----
# cpy y r / inc x / dec r / jnz r -2 / dec w / jnz w -5 <===> x <- x + y*w du jour 12
# inc x / dec y / jnz y -2 <===> x <- x + y

input <-
  get_input("https://adventofcode.com/2016/day/23/input") |>
  (\(.){strsplit(.,"\\n")[[1]]})()

registers <-
  list(a = 12, b = 0, c = 0, d = 0)

i = 1
while(i <= length(input)){
  if(i <= length(input) - 5 && grepl("^cpy",input[i]) && grepl("^inc",input[i + 1]) && grepl("^dec",input[i + 2]) && grepl("^jnz",input[i + 3]) && grepl("^dec",input[i + 4]) && grepl("^jnz",input[i + 5])){
    y <- strsplit(input[i]," ")[[1]][2]
    r <- strsplit(input[i]," ")[[1]][3]
    x <- strsplit(input[i + 1]," ")[[1]][2]
    z <- strsplit(input[i + 3]," ")[[1]][2:3]
    w <- strsplit(input[i + 4]," ")[[1]][2]
    v <- strsplit(input[i + 5]," ")[[1]][2:3]
    if(x != r && x != w && w != r && all(z == c(r,"-2")) && all(v == c(w,"-5")) && registers[[w]] > 0){
      y <- ifelse(y %in% letters, registers[[y]], as.numeric(y))
      registers[[x]] <- registers[[x]] + y * registers[[w]]
      registers[[r]] <- 0
      registers[[w]] <- 0
      i = i + 6
    } else {
      i = i + 1
    }
  } else if(i <= length(input) - 2 && grepl("^inc",input[i]) && grepl("^dec",input[i + 1]) && grepl("^jnz",input[i + 2])){
    x <- strsplit(input[i]," ")[[1]][2]
    y <- strsplit(input[i + 1]," ")[[1]][2]
    z <- strsplit(input[i + 2]," ")[[1]][2:3]
    if(x != y && all(z == c(y,"-2"))){
      registers[[x]] <- registers[[x]] + registers[[y]]
      registers[[y]] <- 0
      i = i + 3
    } else {
      i = i + 1
    }
  } else if(grepl("^cpy",input[i])){
    y <- strsplit(input[i]," ")[[1]][3]
    x <- strsplit(input[i]," ")[[1]][2]
    if(x %in% letters){
      registers[[y]] <- registers[[x]]
    } else {
      registers[[y]] <- as.numeric(x)
    }
    i = i + 1
  } else if(grepl("^inc",input[i])){
    x <- strsplit(input[i]," ")[[1]][2]
    registers[[x]] <- registers[[x]] + 1
    i = i + 1
  } else if(grepl("^dec",input[i])){
    x <- strsplit(input[i]," ")[[1]][2]
    registers[[x]] <- registers[[x]] - 1
    i = i + 1
  } else if(grepl("^tgl",input[i])){
    x <- strsplit(input[i]," ")[[1]][2]
    x <- ifelse(x %in% letters, registers[[x]], as.numeric(x))
    j <- i + x
    if(j >= 1 && j <= length(input)){
      op <- strsplit(input[j]," ")[[1]][1]
      if(op == "inc"){
        input[j] <- paste("dec", strsplit(input[j]," ")[[1]][2])
      } else if(op == "dec"){
        input[j] <- paste("inc", strsplit(input[j]," ")[[1]][2])
      } else if(op == "tgl"){
        input[j] <- paste("inc", strsplit(input[j]," ")[[1]][2])
      } else if(op == "cpy"){
        input[j] <- paste("jnz", paste(strsplit(input[j]," ")[[1]][2:3], collapse = " "))
      } else if(op == "jnz"){
        input[j] <- paste("cpy", paste(strsplit(input[j]," ")[[1]][2:3], collapse = " "))
      }
    }
    i = i + 1
  } else if(grepl("^jnz",input[i])){
    y <- strsplit(input[i]," ")[[1]][3]
    y <- ifelse(y %in% letters, registers[[y]], as.numeric(y))
    x <- strsplit(input[i]," ")[[1]][2]
    x <- ifelse(x %in% letters, registers[[x]], as.numeric(x))
    if(x == 0){
      i = i + 1
    } else {
      i = i + y
    }
  }
}

solution2 <-
  registers[["a"]]
