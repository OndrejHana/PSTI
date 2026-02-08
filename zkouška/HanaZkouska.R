# 1) 4 stredni skoly

An <- 28
Bn <- 43
Cn <- 56
Dn <- 27

As <- 21
Bs <- 39
Cs <- 52
Ds <- 27

N <- An + Bn + Cn + Dn
Ns <- As + Bs + Cs + Ds

P1.1 <- round(Ns/N, 3)

P1.2 <- round(As / Ns, 3)

P1.3AandB <- (Cn - Cs) / Cn
P1.3B <- (N - Ns) / N
P1.3 <- round(P1.3AandB / P1.3B, 3)

P1.4AandB <- Bs / Bn
P1.4B <- Bn / N
P1.4 <- round(P1.4AandB / P1.4B, 3)

cat(P1.1, P1.2, P1.3, P1.4)

# 2) Doba čekání na obsloužení na poště

a <- 0      # minimum
b <- 20     # maximum
n_visits <- 15  # počet návštěv

# X rovnoměrně rozdělené 
EX <- (a + b) / 2
VarX <- (b - a)^2 / 12
SD_X <- sqrt(VarX)


# součet 15 nezávislých stejně rozdělených veličin
# blíží se k normálnímu rozdělení
# E(Y) = n * E(X)
EY <- n_visits * EX
# Var(Y) = n * var(X)
VarY <- n_visits * VarX
SD_Y <- sqrt(VarY)

z200 <- (200 - EY) / SD_Y
PYgt200 <- round(1 - pnorm(z200), 3)

cat("Pravděpodobnost celkové doby čekání >200 je ", PYgt200)

	
z140 <- (140 - EY) / SD_Y
PYlt140 <- round(pnorm(z140), 3)

cat("Pravděpodobnost celkové doby čekání <140 je ", PYlt140)

# 3. Firma tvrdí životnost spotřebiče

# h0 µ = 85000
# h1 µ != 85000

mu <- 85000
data <- c(85704.01, 85189.70, 85500.77,85552.04, 85087.34, 85101.93, 85405.37, 86324.66, 84433.50, 85915.76, 85733.07, 86244.17, 85287.07, 85759.01, 85686.97, 85120.24,86345.51, 86312.28, 85990.15, 86610.78, 85890.94, 84606.39, 85098.71, 84642.77, 85168.62)
df <- length(data) - 1
alpha <- 0.05

t_stat <- (mean(data) - mu) / (sd(data) / sqrt(length(data)))

t_krit <- qt(1 - alpha/2, df)
cat("Kritický obor W: (-∞, -", round(t_krit, 4), ") ∪ (", round(t_krit, 4), ", +∞)\n\n")

p <- 2 * (1 - pt(abs(t_stat), df))

if (abs(t_stat) > t_krit) {
	cat("Testová statistika |t| = ", round(abs(t_stat), 4), " padá do kritického oboru W.\n")
	cat("p-hodnota = ", round(p, 4), " < α = ", alpha, "\n")
	cat("ZAMÍTÁME nulovou hypotézu H0 na hladině významnosti α = 0.05\n")
} else {
	cat("Testová statistika |t| = ", round(abs(t_stat), 4), " NEpadá do kritického oboru W.\n")
	cat("p-hodnota = ", round(p, 4), " > α = ", alpha, "\n")
	cat("NEZAMÍTÁME nulovou hypotézu H0 na hladině významnosti α = 0.05\n")
}

# kontrola pomocí vestavěnné funkce
t.test(data, mu = 85000, alternative = "two.sided", conf.level = 0.05)


# 4) Tým vývojářů nasazuje skript

n <- 150  # celkový počet nasazení
x <- 129  # počet úspěšných nasazení
p_hat <- x / n  # výběrový podíl
alpha <- 0.05  # hladina významnosti
z_alpha <- qnorm(1 - alpha/2)  # kritická hodnota normálního rozdělení
se <- sqrt(p_hat * (1 - p_hat) / n)

# 1. oboustranný interval

# Meze intervalu
margin_of_error <- z_alpha * se
ci_lower <- p_hat - margin_of_error
ci_upper <- p_hat + margin_of_error

cat("Standardní chyba =", round(se, 3), "\n")
cat("Kritická hodnota =", round(z_alpha, 3), "\n")
cat("Chyba odhadu: E =", round(margin_of_error, 3), "\n")
cat("Interval: [", round(ci_lower, 3), "; ", round(ci_upper, 3), "]\n")
cat("Interval: [", round(ci_lower*100, 3), "%; ", round(ci_upper*100, 3), "%]\n\n")

# 2. levostranný interval

z_alpha_levo <- qnorm(1 - alpha)  # jednostranná kritická hodnota
margin_of_error_levo <- z_alpha_levo * se
ci_lower_levo <- p_hat - margin_of_error_levo

cat("Kritická hodnota =", round(z_alpha_levo, 3), "\n")
cat("Chyba odhadu =", round(margin_of_error_levo, 3), "\n")
cat("Interval: [", round(ci_lower_levo, 3), "; 1]\n")
cat("Interval: [", round(ci_lower_levo*100, 3), "%; 100%]\n\n")