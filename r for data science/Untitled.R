library(tidyverse)

ggplot(data = mpg) + 
	geom_point(mapping = aes(x = displ, y = hwy)) +
	geom_smooth(method = "lm", mapping = aes(x = displ, y = hwy))


my_bar_plot <- ggplot(mpg, aes(x = class)) +
	geom_bar()
my_scatter_plot <- ggplot(mpg, aes(x = cty, y = hwy)) +
	geom_point()
ggsave(filename = "mpg-plot.png", plot = my_bar_plot)
