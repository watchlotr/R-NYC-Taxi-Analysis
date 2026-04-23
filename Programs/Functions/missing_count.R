missing_count <- function(df, count=0){
  
  missing_df <- as_tibble(NULL)
    #creating an empty tibble template
  
  for (col in names(df)){
    count <- count+1
    
    missing_df[count, 1] <- col
    missing_df[count, 2] <- sum(is.na(df[[col]]))
    missing_df[count, 3] <- deparse(substitute(df))
  }
    #loops through each column and calculated the number of NAs
  return(missing_df)
  
}
#Function takes a dataframe/tibble and produces a tibble
#Output contains column name, number of NAs, dataset origin