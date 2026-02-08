library(readxl)

data <- read_excel('~/Desktop/Test1.xlsx')

N <- length(data$X)
K <- ceiling(3.3 * log10(N))

var_roz <- max(data$X) - min(data$X) 
sir_int <- ceiling((var_roz / K) / 10 ) * 10 # zaokrouhlit nahoru na desitky

A1 <- floor(min(data$X) / 10) * 10 # zaokrouhlit dolu na desitky
Bk <- max(ceiling(max(data$X) / 10) * 10, K*sir_int) # vezme vyssi hodnotu mezi nejvyssi hodnotou dat a predpokladanou nejvyssi hranici vypocitaneho poctu intervalu

stopifnot(A1 < min(data$X), Bk > max(data$X))

hranice <- seq(from=A1, to=Bk, by=sir_int)

xk <- (hranice[-1] + hranice[-12]) / 2
kategorie <- cut(data$X, breaks = hranice)
cetnosti <- table(kategorie)

prumer <- mean(data$X)
rozptyl <- var(data$X)
smodch <- sd(data$X)

z <- (data$X - prumer) / smodch
sikmost <- sum(z^3) / N
spicatost <- sum(z^4) / N

prumerKat <- sum(xk * cetnosti) / N
rozptylKat <- sum((xk - prumerKat)^2 * cetnosti) / N
smodchKat <- sqrt(rozptylKat)

zk <- (xk - prumerKat) / rozptylKat
sikmostKat <- sum(cetnosti * zk^3) / N
spicatostKat <- sum(cetnosti * zk^4) / N

nazvy <- c("Průměr", "Rozptyl", "Směrodatná odchylka", "šikmost", "špičatost")
chars <- c(prumer, rozptyl, smodch, sikmost, spicatost)
charKat <- c(prumerKat, rozptylKat, smodchKat, sikmostKat, spicatostKat)
	
data.frame(nazvy, chars, charKat)

barplot(cetnosti)



