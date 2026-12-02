# Draws dag.dagitty with dagitty's own plot (base graphics, no ggplot needed) -> dag.png
library(dagitty)
g <- dagitty(paste(readLines("dag.dagitty"), collapse = "\n"))
png("dag.png", width = 2400, height = 1700, res = 220)
par(mar = c(0, 0, 0, 0))
plot(g, abbreviate.names = FALSE)
dev.off()
