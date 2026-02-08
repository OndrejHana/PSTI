library(nycflights13)
library(tidyverse)

glimpse(flights)

flights |> 
	filter(arr_delay > 120)

flights |> 
	filter(dest == "IAH" | dest == "HOU")

unique(flights$carrier)

flights |> 
	filter(carrier %in% c("UA", "AA", "DL"))
	#filter(carrier == "UA" | carrier == "AA" | carrier == "DL")

flights |> 
	filter(month >= 7 | month <= 9)

flights |> 
	filter(dep_delay <= 0 & arr_delay >= 120)
	
flights |> 
	filter(dep_delay >= 60 & arr_delay <= dep_delay - 30)

flights |>
	arrange(desc(dep_delay))

flights |>
	arrange(dep_time)

flights |> arrange(air_time)

flydays <- flights |> 
	distinct(month, day) |> 
	nrow()
	
flydays == 365
	
fbd <- flights |> 
	distinct(origin, dest, .keep_all = TRUE) |> 
	filter(!is.na(distance))
	arrange(distance)
	

head(fbd, 1)
tail(fbd, 1)

flights |> 
	select(dep_time) |> 
	select(dep_time)

variables <- c("year", "month", "day", "dep_delay", "arr_delay")
flights |> 
	select(any_of(variables))

flights |> select(contains("TIME"))

flights |> 
	group_by(month) |> 
	summarise(max_delay = max(dep_delay, na.rm = TRUE), n = n())

flights |> 
	group_by(dest) |> 
	slice_max(arr_delay, n=1)


flights |> 
	slice_sample(n = 1000)



