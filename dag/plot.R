# Renders the DAG in dag.dagitty to dag.png / dag.svg with ggdag. Run after dag.R.
suppressMessages({library(dagitty); library(ggdag); library(ggplot2)})
g <- dagitty(paste(readLines("dag.dagitty"), collapse = "\n"))
lab <- c(Part = "Part 1 or 2", Context = "Five posts\nshown", Position = "Part comes\nfirst", Question = "Question\nwording",
         Opponent = "Other post:\nstranger or\none of 4 LLMs", Pool = "User pool\n(103 vs 40)", Length = "Post length",
         User = "Target user", Period = "Period", Side = "Side of\nreal post",
         Bonus = "Bonus", MinTime = "Wait before\nanswering", PracticeItem = "Practice\nround", RoundPos = "Round\nposition",
         Distinct = "User\nrecognisable", Typical = "Real post\ntypical", Fit = "Other post\nfits user", AIsigns = "AI-text\nsigns",
         Difficulty = "Round\ndifficulty", Effort = "Effort", Skill = "Skill", Strategy = "Signs\ntrusted",
         Time = "Time spent", Attention = "Attention\nchecks", Choice = "Post chosen", Correct = "Correct")
role <- c(Part = "Manipulated", Opponent = "Manipulated", Side = "Manipulated", RoundPos = "Manipulated", PracticeItem = "Manipulated",
          Context = "Set by part", Position = "Set by part", MinTime = "Set by part", Question = "Set by part",
          Bonus = "Fixed for all", Pool = "Fixed for all",
          Distinct = "Unobserved", Typical = "Unobserved", Fit = "Unobserved", AIsigns = "Unobserved",
          Difficulty = "Unobserved", Effort = "Unobserved", Skill = "Unobserved", Strategy = "Unobserved")
td <- tidy_dagitty(g)
td$data$role <- ifelse(td$data$name %in% names(role), role[td$data$name], "Recorded")
td$data$label <- lab[td$data$name]
route <- function(from, to) ifelse(paste(from, to) %in% c("Context Difficulty", "Distinct Difficulty", "Typical Difficulty", "Fit Difficulty"), "Persona route",
                              ifelse(paste(from, to) %in% c("Opponent AIsigns", "AIsigns Difficulty"), "AI-sign route", "Other"))
td$data$route <- route(td$data$name, td$data$to)
p <- ggplot(td$data, aes(x = x, y = -y, xend = xend, yend = -yend)) +
  geom_dag_edges_link(aes(edge_colour = route, edge_width = route),
                     arrow = grid::arrow(length = grid::unit(7, "pt"), type = "closed"),
                     start_cap = ggraph::rectangle(22, 13, "mm"), end_cap = ggraph::rectangle(22, 13, "mm")) +
  ggraph::scale_edge_colour_manual(values = c("Persona route" = "#1d2bd8", "AI-sign route" = "#c2410c", Other = "grey55"), name = NULL) +
  ggraph::scale_edge_width_manual(values = c("Persona route" = 1.1, "AI-sign route" = 1.1, Other = 0.4), guide = "none") +
  geom_label(aes(label = label, fill = role, linetype = role), size = 3, lineheight = 0.9, linewidth = 0.35,
             label.padding = grid::unit(4, "pt")) +
  scale_fill_manual(values = c(Manipulated = "#dfe6ff", "Set by part" = "#f3e8ff", "Fixed for all" = "#eceef2", Recorded = "#e3f3e6", Unobserved = "white"), name = NULL) +
  scale_linetype_manual(values = c(Manipulated = "solid", "Set by part" = "solid", "Fixed for all" = "solid", Recorded = "solid", Unobserved = "dashed"), name = NULL) +
  scale_y_continuous(expand = expansion(add = 0.5)) + scale_x_continuous(expand = expansion(add = 0.4)) +
  theme_void(base_size = 11) + theme(legend.position = "bottom", plot.background = element_rect(fill = "white", colour = NA))
ggsave("dag.png", p, width = 11, height = 8, dpi = 200)
cat("ok\n")
