Ω <- 6 + 6 + 4
A <- 6
B <- 9
AB <- 3
 
PA <- A/Ω
PB <- B/Ω

PAorB <- (A + B - AB) / Ω
PAandB <- AB/Ω

stopifnot(PAorB == PA + PB - PAandB)

PApoB <- PAandB / PB
PBpoA <- PAandB / PA

PApoB2 <- (PBpoA * PA) / PB

stopifnot(PApoB == PApoB2)

PBpoA2 <- (PApoB * PB) / PA

stopifnot(PBpoA == PBpoA2)
	
# Nezavislost jevu
PAandB == PA*PB # -> nejsou nezávislé
