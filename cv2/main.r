cisla <- c(1.79, 3.28, 4.08, 0.65, 3.43, 3.51,
2.43, 2.45, 2.44, 2.11, 2.52, 2.00, 2.22, 3.06, 3.96)

vyber <- c(2, 4, 7, 13)
cisla2 <- cisla[vyber] + 10

hist(cisla, col = "red", main = "Histogram cisla")
boxplot(cisla, col = "blue", main = "Boxplot cisla")

# test co to udela, kdyz chci zachovat vsechny prvky, ale upravit jen ty z vyberu
cisla3 <- cisla
cisla3[vyber] <- cisla3[vyber] + 10

# Počet řádků
num_rows <- 4
# Počet sloupců
num_cols <- 3
even_numbers <- seq(from = 2, by = 2, length.out = num_rows * num_cols)

# Vytvoření matice M
# by_row = TRUE zajistí vyplnění po řádcích
M <- matrix(even_numbers, nrow = num_rows, byrow = TRUE)

M1 <- M
M1[3,] <- M1[3,] - 3

M2 <- t(M1)

M3 <- cbind(M2, 1)

M4 <- rbind(M3, rep(c(6,10), 3,length.out = 5))
M4 <- rbind(M4, rep(c(1,0), 3, length.out=5))
