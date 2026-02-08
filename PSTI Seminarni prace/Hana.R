# 1
# Obec Lednová má celkem 986 domácností, ve kterých je 3478 osob. Počty různých domácností v obci jsou
# následující:

N <- 986

N1 <- 53
N2 <- 105
N3 <- 152
N4 <- 621
N5 <- 55

PocCelk <- choose(N, 3)

# a) Bude právě 1 dvoučlenná domácnost?
Nbez2 <- N - N2
PocBez2 <- N2 * choose(Nbez2, 2)

P1a <- round(PocBez2 / PocCelk, 3)

# b) Bude alespoň 1 čtyřčlenná domácnost?
Nbez4 <- N - N4
PocBez4 <- choose(Nbez4, 3)

P1b <- round(1 - (PocBez4 / PocCelk), 3)

# c) Bude nejvýše 1 tříčlenná domácnost?
# = žádná tříčlenná nebo 1 tříčlenná
Nbez3 <- N - N3
PocNejJed3 <- choose(Nbez3, 3) + (N3 * choose(Nbez3, 2))

P1c <- round(PocNejJed3 / PocCelk, 3)

# d) Budou jen domácnosti do 3 členů a přitom každá domácnost bude mít jiný počet členů?
pocRuzDo3 <- N1 * N2 * N3
P1d <- round(pocRuzDo3 / PocCelk, 3)



# 2.q) 
## [1] "q) Hypergeometricke rozdeleni: N = 45, M = 20, n = 9"

Nh <- 45
Mh <- 20
nh <- 9

Df <- c(max(0, Mh-Nh+nh), min(Mh, nh))

E2 <- nh * (Mh/Nh)
var2 <- nh * (Mh/Nh) * (1 - (Mh/Nh)) * (Nh-nh)/(Nh-1)

# a) Pravděpodobnost, že se náhodná veličina realizuje hodnotou vyšší než 5
Pleq5 <- phyper(q = 5, m = Mh, n = Nh - Mh, k = nh)
P2a <- round(1 - Pleq5, 3)

# b) Pravděpodobnost, že se náhodná veličina Realizuje hodnotou alespoň 4 a zároveň nejvýše 8
leq8 <- phyper(q = 8, m = Mh, n = Nh - Mh, k = nh)
mt4 <- 1 - phyper(q = 3, m = Mh, n = Nh - Mh, k = nh)

P2b <- round(mt4 * leq8, 3)

# 3.m) Spojité rozdělení - normální
## [1] "m) mu = 2.8, sigma = 2.5"

mu <- 2.8
sigma <- 2.5

E3 <- mu
var3 <- sigma^2

# a) Pravděpodobnost, že se náhodná veličina realizuje hodnotou alespoň 3. 
P3a <- round(1 - pnorm(3, mean=mu, sd=sigma), 3)

# b) Pravděpodobnost, že se náhodná veličina realizuje hodnotou nejvýše 2,5.
P3b <- round(pnorm(2.5, mean=mu, sd=sigma), 3)

# c) Pravděpodobnost, že se náhodná veličina realizuje hodnotou alespoň 1, ale zároveň nejvýše 3,5.
P3c <- round(pnorm(3.5, mean=mu, sd=sigma) - pnorm(1, mean=mu, sd=sigma), 3)


# Pomocí funkcí: plot(), dnorm() – pro hustotu,
# pnorm() – pro distribuční funkci, abline() vykreslete graf hustoty a distribuční funkce. V hustotě vyznačte
# střední hodnotu (svislá přerušovaná čára). Křivku hustoty vykreslete modře, distribuční funkci červeně.

x <- seq(mu - 4*sigma, mu + 4*sigma, length.out = 500)

plot(x, dnorm(x, mean = mu, sd = sigma), type = "l", col = "blue", lwd = 2,
		 main = "Hustota N(2.8, 2.5²)",
		 xlab = "x", ylab = "Hustota")
abline(v = mu, lty = 2, lwd = 2)  # střední hodnota
legend("topright", legend = "hustota", col="blue", lty = 1, lwd = 2)


plot(x, pnorm(x, mean = mu, sd = sigma), type = "l", col = "red", lwd = 2,
		 main = "Distribuční funkce N(2.8, 2.5²)",
		 xlab = "x", ylab = "Distribuční funkce")
legend("topleft", legend = "distribuční funkce", col = "red", lty = 1, lwd = 2)


# 4.h) Testy hypoté	z
# Průmyslový proces údajně produkuje předměty o hmotnosti alespoň 500 g. Vzorek 10 předmětů udává tyto
# hmotnosti: 495, 488, 490, 493, 489, 487, 492, 491, 490, 488. Ověřte, zda je tvrzení o hmotnosti předmětů
# správné.

# Nulová hypotéza: µ == 500
# Alternativní hypotéza: µ > 500 (testujeme nahoru)

# Při úspěšném testu můžeme tvrdit, že proces produkuje předměty o hmotnosti alespoň 500 g

weights <- c(495, 488, 490, 493, 489, 487, 492, 491, 490, 488)

mu0 <- 500

t <- (mean(weights) - mu0)/(sd(weights)/sqrt(length(weights)))
p <- pt(t, df = 9)
t_crit <- qt(0.05, df = 9)

if (t > t_crit) {
	cat("Nulová hypotéza je zamítnuta s jistotou α=0.05; p =", p)
	cat("Můžeme tvrdit, že proces produkuje předměty o hmotnosti alespoň 500 g")
} else {
	cat("Nulová hypotéza nemůže být zamítnuta")
}

# Ověření pomocí zabudované funkce
t.test(weights, mu = mu0, alternative = "greater", conf.level = 0.95)
