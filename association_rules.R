install.packages("arules")
install.packages("arulesViz")

library(arules)
library(arulesViz)

groceries <- read.csv(
  "groceries.csv",
  header = FALSE,
  stringsAsFactors = FALSE
)
groceries <- groceries[, -1]

transactions <- apply(groceries, 1, function(x){
  
  x <- x[x != ""]
  x <- x[!is.na(x)]
  
  return(as.character(x))
  
})
transactions <- as(transactions, "transactions")

summary(transactions)

rules <- apriori(
  transactions,
  
  parameter = list(
    
    supp = 0.005,
    
    conf = 0.5
    
  )
)

rules <- subset(rules, subset = lift > 2)

length(rules)
inspect(rules)

rules_sorted <- sort(
  rules,
  by = "lift",
  decreasing = TRUE
)

rules_df <- DATAFRAME(rules_sorted)

write.csv(
  rules_df,
  "association_rules.csv",
  row.names = FALSE
)

plot(rules_sorted)