# Renders the DAG in dag.dagitty to dag.png / dag.svg with ggdag. Run after dag.R.
suppressMessages({library(dagitty); library(ggdag); library(ggplot2)})
g <- dagitty(paste(readLines("dag.dagitty"), collapse = "\n"))
lab <- c(Context = "Persona context\nshown (Part 1)", LLM = "Which LLM", Foil = "Other post:\nstranger or LLM",
         User = "Target user", Period = "Topic and period", Side = "Side of\nreal post",
         Bonus = "Bonus", MinTime = "Minimum\nreading time", Practice = "Practice\nwith feedback", Order = "Round and\npart order",
         Distinct = "User\nrecognisable", Typical = "Real post\ntypical", Fit = "Other post\nfits user", AIsigns = "AI-text\nsigns",
         Difficulty = "Round\ndifficulty", Effort = "Effort", Skill = "Skill", Strategy = "Signs\ntrusted",
         Time = "Time spent", Attention = "Attention\nchecks", Choice = "Post chosen", Correct = "Correct")
role <- c(Context = "Manipulated", LLM = "Manipulated", Foil = "Manipulated", Side = "Manipulated",
          Bonus = "Fixed for all", MinTime = "Fixed for all", Practice = "Fixed for all",
          Distinct = "Unobserved", Typical = "Unobserved", Fit = "Unobserved", AIsigns = "Unobserved",
          Difficulty = "Unobserved", Effort = "Unobserved", Skill = "Unobserved", Strategy = "Unobserved")
td <- tidy_dagitty(g)
td$data$role <- ifelse(td$data$name %in% names(role), role[td$data$name], "Recorded")
td$data$label <- lab[td$data$name]
route <- function(from, to) ifelse(paste(from, to) %in% c("Context Difficulty", "Distinct Difficulty", "Typical Difficulty", "Fit Difficulty"), "Persona route",
                              ifelse(paste(from, to) %in% c("Foil AIsigns", "LLM AIsigns", "AIsigns Difficulty"), "AI-sign route", "Other"))
td$data$route <- route(td$data$name, td$data$to)
p <- ggplot(td$data, aes(x = x, y = -y, xend = xend, yend = -yend)) +
  geom_dag_edges_arc(aes(edge_colour = route, edge_width = route), curvature = 0.12,
                     arrow = grid::arrow(length = grid::unit(7, "pt"), type = "closed"),
                     start_cap = ggraph::circle(11, "mm"), end_cap = ggraph::circle(11, "mm")) +
  ggraph::scale_edge_colour_manual(values = c("Persona route" = "#1d2bd8", "AI-sign route" = "#c2410c", Other = "grey55"), name = NULL) +
  ggraph::scale_edge_width_manual(values = c("Persona route" = 1.1, "AI-sign route" = 1.1, Other = 0.4), guide = "none") +
  geom_label(aes(label = label, fill = role, linetype = role), size = 3, lineheight = 0.9, label.size = 0.35,
             label.padding = grid::unit(4, "pt")) +
  scale_fill_manual(values = c(Manipulated = "#dfe6ff", "Fixed for all" = "#eceef2", Recorded = "#e3f3e6", Unobserved = "white"), name = NULL) +
  scale_linetype_manual(values = c(Manipulated = "solid", "Fixed for all" = "solid", Recorded = "solid", Unobserved = "dashed"), name = NULL) +
  scale_y_continuous(expand = expansion(add = 0.5)) + scale_x_continuous(expand = expansion(add = 0.4)) +
  theme_void(base_size = 11) + theme(legend.position = "bottom", plot.background = element_rect(fill = "white", colour = NA))
ggsave("dag.png", p, width = 10, height = 7, dpi = 200)
ggsave("dag.svg", p, width = 10, height = 7)
cat("ok\n")
