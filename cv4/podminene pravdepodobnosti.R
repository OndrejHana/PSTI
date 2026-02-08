vcasVzlet <- 0.92
vcasPristani <- 0.84
vcasVzletIPristani <- 0.79

# kdyz jsme vzletly vcas, jaka je pravdepodobnost, ze pristaneme vcas
# => P(A|B)
vcasVzletIPristani / vcasVzlet

# letadlo pristalo vcas, jaka je pravdepodobnost, ze i vcas vzletlo
# => P(B|A)
vcasVzletIPristani / vcasPristani

# jsou jevy vzlet a pristani nezavisle?
vcasVzlet * vcasPristani == vcasVzletIPristani

n <- 1000
M <- 80 # maily s malwarem
S <- 200 # spam maily
MS <- 60 # email ve spamu je malware

PM <- M/n
PS <- S/n
PMS <- MS/n

# a) Jaka je pravděpodobnost, ze mail je s malwarem, kdyz JE oznacen jako spam?
# PMpodS = P(M|S)
PMpodS <- PMS/PS 

MnotS <- M - MS
PMnotS <- MnotS/n

# b) Jaka je pravdepodobnost, ze mail je s malwarem, kdyz NENI oznacen jako spam?
# PMpodMnotS =P(M|M\S) = P(M|MnotS)

PMpodMnotS <- PMnotS/(1-PS)
