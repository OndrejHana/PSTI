ggplot(penguins, aes(flipper_len, body_mass)) + 
	geom_point(aes(colour = bill_dep)) +
	stat_smooth()

penguins |>
	ggplot(aes(flipper_len, body_mass)) +
	geom_point(aes(colour = bill_dep)) +
	stat_smooth()

penguins |> 
	ggplot(aes(species)) + 
	geom_bar()

penguins |> 
	ggplot(aes(fct_infreq(species))) + 
	geom_bar()

penguins |> 
	ggplot(aes(y = species)) + 
	geom_bar()

ggplot(penguins, aes(x = species)) +
	geom_bar(color = "red")


penguins |> 
	ggplot(aes(bill_len)) +
	geom_histogram(bins = 25)

diamonds |>  
	ggplot(aes(carat)) +
	geom_histogram() + 
	scale_y_log10()

