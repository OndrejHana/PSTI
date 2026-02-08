n <- 16
A <- 6
B <- 9
AB <- 3

PA <- A/n
PB <- B/n
PAorB <- (A+B-AB)/n
PAandB <- AB/n # <=> PA * PB

# P(A|B) podminena pravdepodobnost

PPAB <- PAandB/PB
PPBA <- PAandB/PA

pV <- 0.35
pH <- 0.55
pVprH <- 0.2

pVH <- pV * pH
pvpodh <- pVprH/p