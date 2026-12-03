# Renders the DAG in dag.dagitty to dag.png with ggdag. Run after dag.R.
suppressMessages({library(dagitty); library(ggdag); library(ggplot2)})
g <- dagitty(paste(readLines("dag.dagitty"), collapse = "\n"))
lab <- c(Part = "Part 1 or 2", Context = "Five posts shown", Position = "Part comes first", MinTime = "Wait before answering",
         Question = "Question wording", Opponent = "Other post:\nstranger or 4 LLMs", Pool = "User pool\n(103 or 40)",
         User = "Target user", Period = "Period", Side = "Side of real post", Bonus = "Bonus", PracticeItem = "Practice round",
         RoundPos = "Round position", Distinct = "User recognisable", Typical = "Real post typical", Fit = "Other post fits user",
         AIsigns = "AI-text signs", Length = "Post length", Difficulty = "Round difficulty", Effort = "Effort", Skill = "Skill",
         Strategy = "Cues trusted", Time = "Time spent", Attention = "Attention checks", Choice = "Post chosen", Correct = "Correct")
role <- c(Part = "Manipulated", Opponent = "Manipulated", Side = "Manipulated", RoundPos = "Manipulated", PracticeItem = "Manipulated",
          Context = "Set by the part", Position = "Set by the part", MinTime = "Set by the part", Question = "Set by the part",
          Bonus = "Same for everyone", Pool = "Same for everyone",
          Distinct = "Not observed", Typical = "Not observed", Fit = "Not observed", AIsigns = "Not observed",
          Difficulty = "Not observed", Effort = "Not observed", Skill = "Not observed", Strategy = "Not observed")
td <- tidy_dagitty(g)
td$data$role <- factor(ifelse(td$data$name %in% names(role), role[td$data$name], "Recorded"),
                       levels = c("Manipulated", "Set by the part", "Same for everyone", "Recorded", "Not observed"))
td$data$label <- lab[td$data$name]
e <- paste(td$data$name, td$data$to)
td$data$route <- ifelse(e %in% c("Context Difficulty", "Distinct Difficulty", "Typical Difficulty", "Fit Difficulty"), "Persona route",
                 ifelse(e %in% c("Opponent AIsigns", "AIsigns Difficulty"), "AI-sign route", "Other causes"))
td$data$route <- factor(td$data$route, levels = c("Persona route", "AI-sign route", "Other causes"))
bands <- data.frame(ymin = -c(4.25, 6.4, 9.5), ymax = -c(-0.3, 4.25, 6.4), lab = c("The two posts", "The part", "The participant"))
cap <- ggraph::rectangle(30, 9, "mm")
p <- ggplot(td$data, aes(x = x, y = -y, xend = xend, yend = -yend)) +
  geom_rect(data = bands, aes(xmin = -0.45, xmax = 5.25, ymin = ymin, ymax = ymax), inherit.aes = FALSE,
            fill = c("#f6f7fb", "#fbf8fe", "#f6f9f6"), colour = NA) +
  geom_text(data = bands, aes(x = -0.4, y = ymax - 0.12, label = lab), inherit.aes = FALSE, hjust = 0, vjust = 1,
            size = 3.2, colour = "grey45", fontface = "bold") +
  geom_dag_edges_link(aes(edge_colour = route, edge_width = route),
                      arrow = grid::arrow(length = grid::unit(5, "pt"), type = "closed"), start_cap = cap, end_cap = cap) +
  ggraph::scale_edge_colour_manual(values = c("Persona route" = "#2b44c9", "AI-sign route" = "#c2410c", "Other causes" = "#a3a8b0"), name = NULL) +
  ggraph::scale_edge_width_manual(values = c("Persona route" = 1, "AI-sign route" = 1, "Other causes" = 0.35), guide = "none") +
  geom_label(aes(label = label, fill = role, linetype = role), size = 3, lineheight = 0.9, linewidth = 0.3, colour = "grey15",
             label.r = grid::unit(3, "pt"), label.padding = grid::unit(3.5, "pt")) +
  scale_fill_manual(values = c(Manipulated = "#dbe3ff", "Set by the part" = "#efe3fb", "Same for everyone" = "#eceef2",
                               Recorded = "#dff1e3", "Not observed" = "white"), name = NULL) +
  scale_linetype_manual(values = c(Manipulated = "solid", "Set by the part" = "solid", "Same for everyone" = "solid",
                                   Recorded = "solid", "Not observed" = "22"), name = NULL) +
  coord_cartesian(xlim = c(-0.4, 5.2), ylim = c(-9.45, 0.25), expand = FALSE) +
  theme_void(base_size = 10) +
  theme(legend.position = "bottom", legend.box = "vertical", legend.spacing.y = grid::unit(0, "pt"),
        plot.background = element_rect(fill = "white", colour = NA), plot.margin = margin(8, 8, 4, 8))
ggsave("dag.png", p, width = 11.3, height = 8, dpi = 200)
cat("ok\n")
