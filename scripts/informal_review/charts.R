# Figures for docs/informal-sector-review.md, drawn from aggregate tables only.
# Run inside report/ after make_tables.py (it reads report/t_*.csv and ../out/regions.json,
# the JSON summaries that wbes_data_lab.py returns). Writes fig1 to fig6 as PNG.
suppressPackageStartupMessages({library(ggplot2); library(jsonlite)})
navy <- "#0d2240"; ink2 <- "#52514e"; grid <- "#e6e4df"
S1 <- "#2a78d6"; S2 <- "#eb6834"; S3 <- "#1baf7a"; S4 <- "#eda100"; S5 <- "#e87ba4"; S6 <- "#008300"
th <- theme_minimal(base_size = 10) + theme(
  plot.title = element_text(colour = navy, face = "bold", size = 11.5),
  plot.subtitle = element_text(colour = ink2, size = 9),
  plot.caption = element_text(colour = ink2, size = 7.5, hjust = 0),
  axis.text = element_text(colour = ink2), axis.title = element_text(colour = ink2, size = 9),
  panel.grid.major = element_line(colour = grid, linewidth = 0.3), panel.grid.minor = element_blank(),
  legend.position = "top", legend.justification = "left", legend.title = element_blank(), legend.key.height = unit(10, "pt"), legend.spacing.y = unit(0, "pt"), legend.margin = margin(0, 0, 0, 0),
  plot.background = element_rect(fill = "white", colour = NA), plot.title.position = "plot",
  plot.caption.position = "plot")
save <- function(p, f, h) ggsave(f, p, width = 7, height = h, dpi = 200, bg = "white")
wr <- function(x, w = 105) paste(strwrap(x, w), collapse = "\n")
cov <- read.csv("t_coverage.csv", stringsAsFactors = FALSE)
est <- read.csv("t_informal_est.csv", stringsAsFactors = FALSE)
src <- "Source: KCT analysis of the World Bank Enterprise Surveys (Informal Sector Enterprise Surveys raw database, 20 Nov 2026; Indicators Database, Global Methodology, 11 Nov 2026)."

# Figure 1: coverage
cov$label <- factor(cov$label, levels = rev(cov$label))
p1 <- ggplot(cov, aes(x = interviews, y = label)) +
  geom_col(fill = S1, width = 0.7) +
  geom_text(aes(label = paste0(format(interviews, big.mark = ","), "  (", n_cities, ifelse(n_cities == 1, " city)", " cities)"))),
            hjust = -0.05, size = 2.7, colour = ink2) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.28)), labels = function(x) format(x, big.mark = ",")) +
  labs(title = "Informal Sector Enterprise Surveys in the zip: 22 surveys, 21 economies, 78 cities",
       subtitle = wr("Completed interviews per survey, oldest first. Each survey covers named cities, not the whole country."),
       x = "Interviews", y = NULL, caption = wr(src, 140)) + th + theme(panel.grid.major.y = element_blank())
save(p1, "fig1_coverage.png", 5.2)

# Figure 2: same city, formal vs informal, bank account
regs <- fromJSON("../out/regions.json")
pairs <- data.frame(
  iso  = c("AFG","BGD","BGD","BGD","KHM","CAF","COD","IRQ","IRQ","IRQ","IRQ","IDN","LAO","MOZ","MOZ","PER","PER","TZA","ZMB","ZMB","ZMB","ZWE"),
  city = c("Kabul","Dhaka MA","Chittagong MA","Cox's Bazar","Phnom Penh","Bangui","Kinshasa","Baghdad","Basrah","Najaf","Sulaymaniyah","Jakarta DKI (Java)","Vientiane","Maputo","Nampula","Lima","Trujillo","Dar es Salaam","Kitwe","Lusaka","Ndola","Harare"),
  a2x  = c("Kabul","Dhaka City","Chattogram","Cox'S Bazar","Phnom Penh","Bangui","Kinshasa","Baghdad","Basrah","Najaf","Sulaymaniyah","Special Capital Region Of Jakarta","Vientiane","Maputo (Greater)","Nampula","Lima","Trujillo","Dar-Es-Salaam","Kitwe","Lusaka","Ndola","Harare"),
  wave = c("Afghanistan2025",rep("Bangladesh2022",3),"Cambodia2024","Central African Republic2023","Congo Dem Rep2024",rep("Iraq2021",4),"Indonesia2023","Lao PDR2026",rep("Mozambique2018",2),rep("Peru2022",2),"Tanzania2023",rep("Zambia2020",3),"Zimbabwe2017"),
  stringsAsFactors = FALSE)
rows <- list()
for (i in seq_len(nrow(pairs))) {
  pr <- pairs[i, ]
  ie <- est[est$wave == pr$wave & est$city == pr$city & est$var == "bank_account", ]
  fr <- regs[regs$iso == pr$iso & regs$a2x == pr$a2x, ]
  if (nrow(ie) == 1 && nrow(fr) == 1) {
    rows[[length(rows) + 1]] <- data.frame(city = paste0(pr$city, " (", pr$iso, ")"),
      informal = ie$est, lo = if (ie$se > 0) max(0, ie$est - 1.96 * ie$se) else NA, hi = if (ie$se > 0) min(100, ie$est + 1.96 * ie$se) else NA, n_inf = ie$n,
      formal = fr$fin15, n_for = fr$fin15_n, iyear = as.integer(substr(pr$wave, nchar(pr$wave) - 3, nchar(pr$wave))), fyear = fr$year)
  }
}
cm <- do.call(rbind, rows)
cm$city <- sub("Jakarta DKI \\(Java\\)", "Jakarta", cm$city)
cm$city <- sub(" MA ", " ", cm$city)
cm <- cm[order(cm$informal), ]; cm$city <- factor(cm$city, levels = cm$city)
write.csv(cm, "t_city_match_bank.csv", row.names = FALSE)
long <- rbind(data.frame(city = cm$city, v = cm$informal, g = "Informal businesses (city survey)"),
              data.frame(city = cm$city, v = cm$formal, g = "Registered firms, 5+ workers (same city or metro region)"))
p2 <- ggplot() +
  geom_segment(data = cm, aes(y = city, yend = city, x = informal, xend = formal), colour = grid, linewidth = 1) +
  geom_errorbar(data = cm, aes(y = city, xmin = lo, xmax = hi), orientation = "y", colour = S2, width = 0.3, linewidth = 0.4) +
  geom_point(data = long, aes(x = v, y = city, colour = g), size = 2.6) +
  scale_colour_manual(values = c("Informal businesses (city survey)" = S2, "Registered firms, 5+ workers (same city or metro region)" = S1)) +
  scale_x_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(title = "Same question, same city, different populations: bank accounts",
       subtitle = wr("Share with a bank account for the business. Whiskers on the informal points show 95% confidence intervals (none for Harare 2017, whose file has no cluster identifiers). Survey years differ by up to 2 years."),
       x = NULL, y = NULL, caption = wr(paste("Informal: k10 'has a bank account to run this business'. Formal: fin15 'checking or savings account'.", src), 140)) +
  th + guides(colour = guide_legend(nrow = 2))
save(p2, "fig2_city_bank.png", 6.0)

# Figure 3: reasons for not applying for a loan (informal)
why <- c(why_no_need = "No need for a loan", why_complex_proc = "Procedures too complex", why_rates_high = "Interest rates too high",
         why_no_guarantee = "No required guarantee", why_not_registered = "Not registered, so would not get it", why_other = "Other")
w <- est[est$city == "ALL" & est$var %in% names(why) & !is.na(est$est) & est$n >= 30, ]
keepw <- names(which(tapply(w$est, w$wave, function(x) abs(sum(x) - 100) < 1)))
w <- w[w$wave %in% keepw, ]
w$reason <- factor(why[w$var], levels = rev(unname(why)))
ord <- w[w$var == "why_no_need", ]; ord <- ord$label[order(ord$est)]
w$label <- factor(w$label, levels = ord)
p3 <- ggplot(w, aes(x = est, y = label, fill = reason)) +
  geom_col(width = 0.72, colour = "white", linewidth = 0.4) +
  scale_fill_manual(values = setNames(c(S1, S2, S3, S4, S5, S6), unname(why)), breaks = unname(why)) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.03))) +
  labs(title = "Why informal businesses do not apply for loans",
       subtitle = wr("Main reason given by businesses that did not apply in the last year (survey-weighted shares, surveyed cities combined)."),
       x = NULL, y = NULL, caption = wr(paste("Question k18; not asked in Afghanistan 2025, Lao PDR 2026, Sao Tome and Principe 2026, Sri Lanka 2026 or Yemen 2026.", src), 140)) +
  th + guides(fill = guide_legend(nrow = 2)) + theme(panel.grid.major.y = element_blank())
save(p3, "fig3_loan_reasons.png", 5.4)

# Figure 4: weights matter
sens <- read.csv("t_weight_sens.csv", stringsAsFactors = FALSE)
s <- sens[sens$var == "home_based" & !is.na(sens$unweighted), ]
s$weighted <- ifelse(is.na(s$wweak), s$wmedian, s$wweak)
s <- s[order(s$weighted), ]; s$label <- factor(s$label, levels = s$label)
sl <- rbind(data.frame(label = s$label, v = s$unweighted, g = "Unweighted share of interviews"),
            data.frame(label = s$label, v = s$weighted, g = "Survey-weighted estimate"))
p4 <- ggplot() +
  geom_segment(data = s, aes(y = label, yend = label, x = unweighted, xend = weighted), colour = grid, linewidth = 1) +
  geom_point(data = sl, aes(x = v, y = label, colour = g), size = 2.4) +
  scale_colour_manual(values = c("Unweighted share of interviews" = "#8a8984", "Survey-weighted estimate" = S1)) +
  scale_x_continuous(limits = c(0, 70), labels = function(x) paste0(x, "%")) +
  labs(title = "Weights change the answer: share of informal businesses run from home",
       subtitle = wr("Ignoring the weights moves this figure by up to 30 points. Choosing between the three weights moves it by 5 points at most."),
       x = NULL, y = NULL, caption = wr(paste("Weight: wweak (wmedian for Mozambique 2018 and Zimbabwe 2017).", src), 140)) + th
save(p4, "fig4_weights.png", 5.6)

# Figure 5: mean vs median for in3 (formal, latest surveys)
lt <- read.csv("t_latest.csv", stringsAsFactors = FALSE)
q <- lt[!is.na(lt$in3_mean) & !is.na(lt$in3_median), ]
p5 <- ggplot(q, aes(x = in3_median, y = in3_mean)) +
  geom_abline(slope = 1, intercept = 0, colour = "#8a8984", linetype = "dashed") +
  geom_point(colour = S1, size = 1.8, alpha = 0.8) +
  scale_x_sqrt(breaks = c(0, 1, 2, 4, 8, 16)) + scale_y_sqrt(breaks = c(0, 1, 2, 4, 8, 16)) +
  coord_equal(xlim = c(0, 16), ylim = c(0, 16)) +
  labs(title = "Outage duration: the published median and the dashboard's mean differ",
       subtitle = wr("Latest formal survey per economy (181). Hours of a typical outage, in3. Points above the dashed line: mean > median."),
       x = "Survey-weighted median (how the Enterprise Surveys publish in3)", y = "Survey-weighted mean (how the dashboard computes it today)",
       caption = wr(src, 105)) + th + theme(plot.title.position = "plot", plot.caption.position = "plot")
save(p5, "fig5_mean_median.png", 5.4)

# Figure 6: formal firms on informal competition, by region
reg <- c(`1` = "Sub-Saharan Africa", `2` = "East Asia and Pacific", `3` = "Europe and Central Asia", `4` = "Latin America and Caribbean",
         `5` = "Middle East, N. Africa, Afghanistan, Pakistan", `6` = "South Asia", `7` = "North America")
lt$rname <- reg[as.character(lt$region)]
agg <- do.call(rbind, lapply(split(lt, lt$rname), function(d) data.frame(rname = d$rname[1], n = nrow(d),
  infor1 = mean(d$infor1_mean, na.rm = TRUE), infor2 = mean(d$infor2_mean, na.rm = TRUE))))
agg <- agg[agg$rname != "North America", ]
agg$rlab <- paste0(agg$rname, " (", agg$n, ")")
agg$rlab <- factor(agg$rlab, levels = agg$rlab[order(agg$infor1)])
al <- rbind(data.frame(rlab = agg$rlab, v = agg$infor1, g = "Compete against unregistered or informal firms (infor1)"),
            data.frame(rlab = agg$rlab, v = agg$infor2, g = "Informal competitors a major or very severe constraint (infor2)"))
p6 <- ggplot(al, aes(x = v, y = rlab, fill = g)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.72, colour = "white", linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.0f%%", v)), position = position_dodge(width = 0.78), hjust = -0.15, size = 2.6, colour = ink2) +
  scale_fill_manual(values = c(S1, S2)) +
  scale_x_continuous(limits = c(0, 70), labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
  labs(title = "How registered firms see informal competition",
       subtitle = wr("Simple average of each economy's latest formal survey (number of economies in brackets), as the Enterprise Surveys average regions."),
       x = NULL, y = NULL, caption = wr(src, 140)) + th + guides(fill = guide_legend(nrow = 2)) + theme(panel.grid.major.y = element_blank())
save(p6, "fig6_informal_competition.png", 4.6)
cat("charts done\n")
