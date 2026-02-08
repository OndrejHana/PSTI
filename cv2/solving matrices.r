Left <- matrix(c(
	1,  4, -2,  1,
	4,  1,  3, -2,
	2, -3, -1, -1,
	1, -4,  5,  2
), nrow = 4, byrow = TRUE)

b <- c(8, 6, 14, 15)

print(solve(Left, b))
