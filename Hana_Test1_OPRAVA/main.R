library('readxl')

data <- read_excel('./Test1_OPRAVA.xlsx')
summary(data)
hist(data$X)

# 1.1
N <- length(data$X)
K <- ceiling(1 + 3.3*log10(N))
VR <- ceiling((max(data$X) - min(data$X))/10)*10
SirInt <- ceiling((VR/K)/10)*10

A1 <- floor(min(data$X)/10)*10
DMax <- ceiling(max(data$X)/10)*10
Bk <- max(K*SirInt, DMax)

stopifnot(A1 < DMax, A1 < min(data$X), Bk > max(data$X))

h <- seq(from = A1, to=Bk, by=SirInt)

# 1.2
MaxInt <- h[-1]
MinInt <- h[-length(h)]

xk <- (MaxInt + MinInt) / 2
nk <- table(cut(data$X, breaks = h, right = TRUE))

# 1.3
z <- (data$X - mean(data$X)) / sd(data$X)
sikmost <- sum(z^3) / N
spicatost <- sum(z^4) / N
CisChar <- c(mean(data$X), var(data$X), sd(data$X), sikmost, spicatost)

# 1.4
prumerKat <- sum(xk * nk) / N
rozptylKat <- sum((xk - prumerKat)^2 * nk) / N
smodchKat <- sqrt(rozptylKat)

zKat <- (xk - prumerKat) / rozptylKat
sikmostKat <- sum(nk * zKat^3) / N
spicatostKat <- sum(nk * zKat^4) / N

CisCharKat <- c(prumerKat, rozptylKat, smodchKat, sikmostKat, spicatostKat)

# 1.5
nazvy <- c("Průměr", "Rozptyl", "Směrodatná odchylka", "šikmost", "špičatost")
data.frame(nazvy, CisChar, CisCharKat)

# 1.6
barplot(nk)



# 2a

nti <- 15

k1 <- 6
c1 <- choose(nti+k1-1, k1)

k2 <- 4
c2 <- choose(nti, k2)
	

# 2b

be <- 6
fe <- 5
t <- 4

v <- fe + be

c3 <-  (choose(v,2) * t) + choose(v,3)








