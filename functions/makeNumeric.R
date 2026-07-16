#################################################################
###### Makes character strings in data into numeric values ######
#################################################################
return_to_numeric <- function(data){
  
  # find columns where LOQ and ULOQ are found
  loqCols <- sapply("<LOQ.*", function(y) grep(y, data))
  uloqCols <- sapply(">ULOQ.*", function(y) grep(y, data))
  
  uloqVet <- c()
  # loop through and replace ULOQ values for numeric limit
  if(length(uloqCols) > 0 & !"integer(0)" %in% as.character(uloqCols)){
    for (i in 1:length(uloqCols)){
      x <- grep(">ULOQ.*", data[, uloqCols[i]])
      out <- gsub("[^0-9.-]", "", data[x, uloqCols[i]])
      data[x,uloqCols[i]] <- out
    uloqVet <- uloqCols
      
    }
  }
  loqVet <- c()
  # loop though and replace LOQ with lower limit (lod)  
  if(length(loqCols) > 0 & !"integer(0)" %in% as.character(loqCols)){
    for (i in 1:length(loqCols)){
      x <- grep("<LOQ.*", data[,loqCols[i]])
      out <- gsub(".*,([^-]*)-.*", "\\1", data[x, loqCols[i]])
      data[x,loqCols[i]] <- out
    loqVet <- loqCols
    }
  }
  
  # convert to numeric data type
  columns <- unique(c(loqVet, uloqVet))
  data[columns] <- sapply(data[columns], as.numeric)
  
  return(data)
}
