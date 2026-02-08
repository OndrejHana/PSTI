library(readxl)

# 1
# 1.1
data <- read_excel('~/Desktop/PSTI Test 1/Test1.xlsx')
N <- length(data$X)
K <- round(1 + 3.3 *log10(N))
vr <- max(data$X) - min(data$X)	
width <- ceiling((vr/K)/10)*10

A1 <- floor(min(data$X))	 
Bk <- A1 + width * K

# 1.2
bords <- seq(from = A1, to = Bk, by = width)	

xk <- (bords[-1]+bords[-length(bords)])/2
nk <- cut(data$X,breaks = bords)	

# 1.3
prumer <- mean(data$X)
rozptyl <- var(data$X)
smodch <- sd(data$X)

z <- (data$X - prumer) / smodch

sikmost <- sum(z^3) / N
spicatost <- sum(z^4) / N


# 1.4
prumerKat <- mean(data$X)
rozptylKat <- var(data$X)
smodchKat <- sd(data$X)

zKat <- (table - prumerKat) / smodchKat

sikmostKat <- sum(zKat^3) / N
spicatostKat <- sum(zKat^4) / N

# 1.5
c1 <- c(prumer, rozptyl, smodch, sikmost, spicatost)
c2 <- c(prumerKat, rozptylKat, smodchKat, sikmostKat, spicatostKat)
char <- table(c1,c2)


# 1.6
t <- table(nk)
barplot(t)

# 2a
n1 <- 14
k <- 12

mag1 <- choose((n1+k-1),k)

n2 <- 7
mag2 <- choose(n,k)

# 2b
f <- 6
b <- 5
t <- 4

fb <- f+b

res <- choose(fb, 2) * choose(t, 1)




