coords <- read.csv("2026/07/coords.csv", header = T)
plot(coords[, c(1,2)])
sum(coords$name == "X")
hasQ <- grepl("Q", coords$name)
coords[hasQ,]
plot(coords[hasQ,c(1,2)], xlim = c(14500, 17000), ylim = c(14000, 15000))
