n <- 1000 # pocet studentu
KF <- 300 # pocet studentu na kombinovane forme
FM <- 500 # pocet studentu managementu
KFFM <- 100 # pocet studentu na kombinovane forme managementu 

pKF <- KF/n
pFM <- FM/n
pKFFM <- KFFM/n # pravdepodobnost kombinovane formy financniho managementu

p1 <- pKFFM/pKF # pravdepodobnost, ze kdyz je student na kombinovane forme, studuje management
p2 <- pKFFM/pFM # pravdepodobnost, ze kdyz student studuje management, je na kombinovane forme

# ---


