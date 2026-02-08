data <- read_excel("~/Downloads/Cv3.xlsx")
interval_count <- round(1 + 3.3*log10(nrow(data)))
interval_width <- ceiling((max(data) - min(data))/(interval_count*10))*10 # zaokrouhlime na desitky
borders <- seq(from = 0, to = 840, by=interval_width)
ints <- cut(data$X, breaks=borders, labels=paste0(borders[-length(borders)], "-", borders[-1]))
xk <- (borders[-1]+borders[-length(borders)])/2 # vektor strednich hodnot intervalu
table <- table(ints) # table s cetnosti intervalu
df <- data.frame(xk, table) # dataframe: mapuje prostredni hodnoty intervalu na jejich cetnost

prumer_prosty <- mean(data$X)
prumer_vazeny <- sum(xk * table) / sum(table)
rozptyl <- var(data$X)


# prumer <- mean(df$xk)
# rozptyl <- var(df$xk)
# smodch <- sd(df$xk)
# sikmost
# spicatost
