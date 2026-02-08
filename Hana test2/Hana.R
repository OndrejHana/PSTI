P <- 420
B <- 273
H <- 145
O <- 139

Ps <- 124
Bs <- 45
Hs <- 30
Os <- 28

N <- P+B+H+O
S <- Ps+Bs+Hs+Os

# 1a) Nahodne vybrany zam. zapojeny do projektu
P1 <- S / N

# 1b) Zamestnanec v projektu je z Prahy
P2 <- Ps / S

# 1c) Zamestnanec neni v projektu, je z Brna
P3 <- Bs / (N-S)

# 1d) Zamestnanec z Hradce je v projektu
P4 <- Hs / H



# 2) Požadavky na helpdesk
# Poissonovo rozdělení
lambda <- 16
# Definiční obor: 0 ... inf
# Střední hodnota E(X) = lambda = 16
# Variabilita var(X) = lambda = 16
sd <- sqrt(lambda)

Pmt14 <- 1 - ppois(13, lambda)
P0 <- dpois(0, lambda = lambda)
Plt11 <- ppois(11, lambda)


# 3) Uniformní rozdělení, čekání na autobus
min <- 0
max <- 120

E3 <- (max + min)/2
var3 <- (max - min)^2 / 12

Plt7 <- punif(7, min, max)

Pmt12 <- 1 - punif(12, min, max)
Plt15 <- punif(15, min, max)
P12to15 <- Pmt12 * Plt15

Pmt8.5 <- 1 - punif(8.5, min, max)

quant <- qunif(c(0.3,0.7,0.95), min, max)
