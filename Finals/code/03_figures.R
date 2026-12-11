# 03_figures.R
# Author: Abishek Nippani | Created: 10 Dec 2026 | Last updated: 10 Dec 2026
# Draws the paper's two figures from output/estimates/: the event-study coefficients (CMM, per SD) and the stage
# split of the 2020-25 change in the roll. Saved as PDF in output/figures/.

source("code/00_setup.R")
theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), legend.position = "bottom"))

# Figure 1: event study, electors and votes; 2020 = 0; 95% CIs from CR3 with t(36)
es <- fread(file.path(EST, "es_cmm.csv"))[outcome %in% c("lel_tot", "lvo_tot")]
es <- rbind(es[, .(outcome, year = as.integer(sub("M_", "", term)), coef, se = se_cr3)],
            data.table(outcome = c("lel_tot", "lvo_tot"), year = 2020L, coef = 0, se = 0))
es[, lab := fifelse(outcome == "lel_tot", "Log electors x 100", "Log votes x 100")]
p1 <- ggplot(es, aes(year, coef, colour = lab)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_pointrange(aes(ymin = coef - qt(.975, 36) * se, ymax = coef + qt(.975, 36) * se), position = position_dodge(1.2)) +
  scale_x_continuous(breaks = c(2015, 2020, 2025)) + scale_colour_manual(values = c("#1b6ca8", "#c0392b")) +
  labs(x = NULL, y = "Coefficient per SD of out-migration", colour = NULL)
ggsave(file.path(FIG, "fig_event_study.pdf"), p1, width = 6, height = 3.8)

# Figure 2: stage split, both designs
st <- fread(file.path(EST, "stage_split.csv"))
st[, stage := factor(rep(c("Total", "1: routine revision", "2: SIR deletions", "3: claims, additions"), 2),
                     levels = c("Total", "1: routine revision", "2: SIR deletions", "3: claims, additions"))]
p2 <- ggplot(st, aes(stage, coef)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_col(fill = "grey70", width = 0.6) +
  geom_errorbar(aes(ymin = coef - qt(.975, 36) * se_cr3, ymax = coef + qt(.975, 36) * se_cr3), width = 0.2) +
  facet_wrap(~design) + labs(x = NULL, y = "Coefficient per SD (100 x log)") +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))
ggsave(file.path(FIG, "fig_stages.pdf"), p2, width = 7, height = 3.8)
cat("03_figures: done\n")
