# analysis/item_pool_simulation.R
#
# Wie viele (leichte) Items braucht ein spaeterer IRT-/CAT-Item-Pool fuer den
# DMT bei Kindern? Nachbau des Bin-and-Union-Verfahrens von Reckase (2010):
#
#   Reckase, M. D. (2010). Designing item pools to optimize the functioning of
#   a computerized adaptive test. Psychological Test and Assessment Modeling,
#   52(2), 127-141.
#
# Vorgehen (pro Szenario):
#   1. Ein Kind mit wahrer Faehigkeit theta ~ N(mu, sd) ziehen.
#   2. Simulierter CAT mit fester Laenge L: Das naechste Item soll eine
#      Schwierigkeit b nahe der aktuellen Schaetzung theta_hat haben. Die
#      Skala ist in "Bins" der Breite w eingeteilt; alle Items in einem Bin
#      gelten als gleichwertig (r-optimal: ein Item im Bin liefert >= ~90 %
#      der maximalen Information, wenn w ~ 1.1; bei w = 0.7 >= ~95 %).
#   3. Antwort nach Rasch-Modell, theta_hat per EAP aktualisieren.
#   4. Pro Bin zaehlen, wie viele Items dieses Kind dort gebraucht hat.
#   5. Pool-Bedarf pro Bin = Maximum ueber alle Kinder (Items sind zwischen
#      Kindern wiederverwendbar, innerhalb eines Kindes nicht) -- das ist
#      die "union" bei Reckase. Zusaetzlich (optional):
#        - randomesque_k: Auswahl zufaellig aus den k passendsten Items
#          -> jeder genutzte Bin braucht mind. k Items (Reckase: k = 15);
#        - max_exposure: kein Item in mehr als diesem Anteil der Tests
#          -> Bin braucht mind. ceiling(Nutzungen / (N * max_exposure)).
#   6. Zusaetzlich wird ein "abgeschnittener" Pool simuliert, der unterhalb
#      von b_floor keine Items hat. So sieht man, wie stark die Messung
#      schwacher Kinder leidet, wenn leichte Items fehlen.
#
# WICHTIGE ANNAHMEN / VEREINFACHUNGEN (bitte bei der Interpretation beachten)
#   - Skala: Alles ist in Logit RELATIV ZUR KINDERPOPULATION angegeben
#     (Standard: Kinder ~ N(0, 1)). Die Senn-Complexity-Werte der DMT-Items
#     sind (noch) nicht auf diese Skala abgebildet -- dafuer braucht es die
#     Kalibrierung mit Pilotdaten (siehe Abschnitt am Ende).
#   - Ein-dimensional, ein Antwortwert pro Trial (global korrekt ja/nein).
#     Die ISLP-Schaetzung pro Instrument und mehrere Attempts pro Trial
#     sind NICHT modelliert.
#   - Kein Lernen (delta = 0). Mit Lernen wandern Kinder im Testverlauf
#     nach oben; der Bedarf an sehr leichten Items waere eher etwas kleiner.
#   - Rasch-Modell (alle Items gleich trennscharf, a = 1).
#
# Benutzung (im Paket-Ordner):
#   & "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" analysis/item_pool_simulation.R
# Ausgabe: Konsole + CSV/PNG in analysis/output/ (gitignored).
#
# Nur Base R (+ grDevices), laeuft auch unter R 4.1.2.

set.seed(20261217)

out_dir <- "analysis/output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---------------------------------------------------------------------
# Parameter
# ---------------------------------------------------------------------
n_examinees <- 2000   # simulierte Kinder pro Replikation
n_reps      <- 10     # Replikationen (Reckase mittelt ueber 10)
bin_width   <- 0.7    # Reckase: 0.6-0.8 liefert kaum Unterschiede
theta_mu    <- 0      # Kinderpopulation (Skala relativ zu den Kindern)
theta_sd    <- 1
easy_cut    <- -1     # "schwache" Kinder / "leichte" Items: unter -1 SD

# Szenarien: Testlaenge L, randomesque k, maximale Exposure-Rate
scenarios <- data.frame(
  name          = c("L6_rein", "L6_k5", "L10_k5", "L10_k15", "L15_k15"),
  L             = c(6, 6, 10, 10, 15),
  randomesque_k = c(1, 5, 5, 15, 15),
  max_exposure  = c(1, 0.25, 0.25, 0.2, 0.2),
  stringsAsFactors = FALSE
)

# Grid fuer EAP-Schaetzung
grid  <- seq(-6, 6, by = 0.05)
prior <- dnorm(grid, theta_mu, theta_sd)

# ---------------------------------------------------------------------
# Ein simulierter CAT fuer ein Kind
#   b_floor: Items unterhalb dieser Schwierigkeit existieren nicht
#            (-Inf = vollstaendiger Pool)
# Rueckgabe: genutzte Bin-Indizes, Posterior-SD am Ende, theta
# ---------------------------------------------------------------------
simulate_one_cat <- function(theta, L, b_floor = -Inf) {
  post <- prior
  bins <- integer(L)
  min_bin <- if (is.finite(b_floor)) ceiling(b_floor / bin_width - 0.5) else -Inf

  for (t in seq_len(L)) {
    theta_hat <- sum(grid * post) / sum(post)
    bin <- round(theta_hat / bin_width)
    bin <- max(bin, min_bin)              # nicht vorhandene leichte Bins
    b   <- bin * bin_width                # Item in Bin-Mitte
    p   <- plogis(theta - b)
    x   <- rbinom(1, 1, p)
    lik <- plogis(grid - b)
    post <- post * if (x == 1) lik else (1 - lik)
    bins[t] <- bin
  }
  theta_hat <- sum(grid * post) / sum(post)
  psd <- sqrt(sum((grid - theta_hat)^2 * post) / sum(post))
  list(bins = bins, psd = psd, theta_hat = theta_hat)
}

# ---------------------------------------------------------------------
# Bin-and-Union fuer ein Szenario (eine Replikation)
# ---------------------------------------------------------------------
run_union <- function(L, randomesque_k, max_exposure, b_floor = -Inf) {
  thetas <- rnorm(n_examinees, theta_mu, theta_sd)
  max_per_person <- integer(0)   # benannt nach Bin-Index
  total_uses     <- integer(0)
  growth <- integer(n_examinees) # Poolgroesse (nur Union) nach n Kindern
  psd    <- numeric(n_examinees)
  theta_hats <- numeric(n_examinees)

  for (i in seq_len(n_examinees)) {
    res <- simulate_one_cat(thetas[i], L, b_floor)
    psd[i] <- res$psd
    theta_hats[i] <- res$theta_hat
    tab <- table(res$bins)
    for (bn in names(tab)) {
      cnt <- as.integer(tab[[bn]])
      old <- if (bn %in% names(max_per_person)) max_per_person[[bn]] else 0L
      max_per_person[bn] <- max(old, cnt)
      oldu <- if (bn %in% names(total_uses)) total_uses[[bn]] else 0L
      total_uses[bn] <- oldu + cnt
    }
    growth[i] <- sum(max_per_person)
  }

  bins <- sort(as.integer(names(max_per_person)))
  key  <- as.character(bins)
  need_union    <- as.integer(max_per_person[key])
  need_random   <- pmax(need_union, randomesque_k)
  need_exposure <- ceiling(as.integer(total_uses[key]) / (n_examinees * max_exposure))
  need          <- pmax(need_random, need_exposure)

  list(
    bins = data.frame(bin = bins, b_center = bins * bin_width,
                      need_union = need_union, need = need,
                      uses = as.integer(total_uses[key])),
    growth = growth,
    psd = data.frame(theta = thetas, psd = psd, theta_hat = theta_hats)
  )
}

# Mittelt die Bin-Tabellen mehrerer Replikationen
average_bins <- function(reps) {
  all <- do.call(rbind, lapply(reps, function(r) r$bins))
  agg <- aggregate(cbind(need_union, need, uses) ~ bin + b_center, data = all,
                   FUN = function(v) sum(v) / length(reps))
  agg[order(agg$bin), ]
}

# Messgenauigkeit in Faehigkeitsgruppen:
#   psd  = mittlere Posterior-SD (wie sicher sich die Schaetzung "glaubt")
#   rmse = tatsaechlicher Schaetzfehler sqrt(mean((theta_hat - theta)^2))
#   bias = mittlere Verzerrung (theta_hat - theta); positiv = ueberschaetzt
# Die Posterior-SD allein unterschaetzt Probleme bei schwachen Kindern,
# weil der Prior ihre Schaetzung zur Mitte zieht (Verzerrung statt Streuung).
group_labels <- c("< -2", "-2 bis -1", "-1 bis 0", "0 bis 1", "1 bis 2", "> 2")
precision_by_group <- function(reps) {
  d <- do.call(rbind, lapply(reps, function(r) r$psd))
  grp <- cut(d$theta, c(-Inf, -2, -1, 0, 1, 2, Inf), labels = group_labels)
  err <- d$theta_hat - d$theta
  data.frame(
    gruppe = group_labels,
    anteil = round(as.vector(table(grp)) / nrow(d), 3),
    psd    = round(as.vector(tapply(d$psd, grp, mean)), 2),
    rmse   = round(as.vector(sqrt(tapply(err^2, grp, mean))), 2),
    bias   = round(as.vector(tapply(err, grp, mean)), 2)
  )
}

# ---------------------------------------------------------------------
# Szenarien laufen lassen
# ---------------------------------------------------------------------
summary_rows <- list()
bin_tables   <- list()

for (s in seq_len(nrow(scenarios))) {
  sc <- scenarios[s, ]
  cat(sprintf("\n=== Szenario %s: L = %d, randomesque k = %d, max. Exposure = %.2f ===\n",
              sc$name, sc$L, sc$randomesque_k, sc$max_exposure))

  reps <- lapply(seq_len(n_reps), function(r)
    run_union(sc$L, sc$randomesque_k, sc$max_exposure))
  bt <- average_bins(reps)
  bt$need <- ceiling(bt$need)
  bin_tables[[sc$name]] <- cbind(scenario = sc$name, bt)

  print(data.frame(b_von = bt$b_center - bin_width / 2,
                   b_bis = bt$b_center + bin_width / 2,
                   Items_noetig = bt$need), row.names = FALSE)

  # Asymptote: Wachstum der reinen Union in der letzten Haelfte
  g <- reps[[1]]$growth
  cat(sprintf("Union waechst in der 2. Haelfte der Kinder noch um %d Items (Asymptote: ~0 erwuenscht).\n",
              g[n_examinees] - g[n_examinees / 2]))

  prec <- precision_by_group(reps)
  cat("Messgenauigkeit nach wahrer Faehigkeit, voller Pool:\n")
  print(prec, row.names = FALSE)

  summary_rows[[sc$name]] <- data.frame(
    scenario       = sc$name,
    L              = sc$L,
    randomesque_k  = sc$randomesque_k,
    max_exposure   = sc$max_exposure,
    pool_total     = sum(bt$need),
    items_b_lt_m1  = sum(bt$need[bt$b_center + bin_width / 2 <= easy_cut + 1e-9]),
    items_b_lt_0   = sum(bt$need[bt$b_center + bin_width / 2 <= 0 + 1e-9]),
    rmse_weak      = prec$rmse[prec$gruppe == "-2 bis -1"],
    bias_weak      = prec$bias[prec$gruppe == "-2 bis -1"],
    rmse_mid       = prec$rmse[prec$gruppe == "-1 bis 0"]
  )
}

summary_tab <- do.call(rbind, summary_rows)
cat("\n=== Zusammenfassung (Items gemittelt ueber Replikationen) ===\n")
print(summary_tab, row.names = FALSE)

# ---------------------------------------------------------------------
# Was passiert, wenn leichte Items fehlen? (abgeschnittener Pool)
# Szenario L10_k5, Pool beginnt erst bei b_floor
# ---------------------------------------------------------------------
cat("\n=== Abgeschnittener Pool (L = 10): Messfehler, wenn leichte Items fehlen ===\n")
floors <- c(-Inf, -2, -1, 0)
trunc_rows <- lapply(floors, function(fl) {
  reps <- lapply(seq_len(3), function(r) run_union(10, 5, 0.25, b_floor = fl))
  p <- precision_by_group(reps)
  data.frame(leichtestes_Item = fl,
             rmse_lt_m2  = p$rmse[1], bias_lt_m2  = p$bias[1],
             rmse_m2_m1  = p$rmse[2], bias_m2_m1  = p$bias[2],
             rmse_m1_0   = p$rmse[3], rmse_0_1    = p$rmse[4])
})
trunc_tab <- do.call(rbind, trunc_rows)
print(trunc_tab, row.names = FALSE)

# ---------------------------------------------------------------------
# Speichern
# ---------------------------------------------------------------------
write.csv(summary_tab, file.path(out_dir, "pool_sim_summary.csv"), row.names = FALSE)
write.csv(do.call(rbind, bin_tables), file.path(out_dir, "pool_sim_bins.csv"), row.names = FALSE)
write.csv(trunc_tab, file.path(out_dir, "pool_sim_truncated.csv"), row.names = FALSE)

png(file.path(out_dir, "pool_sim_bins.png"), width = 1000, height = 600, res = 110)
bt <- bin_tables[["L10_k5"]]
bp <- barplot(bt$need, names.arg = format(bt$b_center, nsmall = 1),
              xlab = "Item-Schwierigkeit (Bin-Mitte, Logit relativ zu Kindern)",
              ylab = "Benoetigte Items", col = "#0a5cff", border = NA,
              main = "Benoetigte Items pro Bin (L = 10, randomesque k = 5, max. Exposure 0.25)")
dens <- dnorm(bt$b_center, theta_mu, theta_sd)
lines(bp, dens / max(dens) * max(bt$need), col = "#e6261f", lwd = 2)
legend("topright", c("Items pro Bin", "Verteilung der Kinder (skaliert)"),
       fill = c("#0a5cff", NA), border = NA, lty = c(NA, 1), col = c(NA, "#e6261f"),
       lwd = c(NA, 2), bty = "n")
dev.off()

cat(sprintf("\nCSV und PNG in %s gespeichert.\n", out_dir))

# ---------------------------------------------------------------------
# Spaeter: Complexity -> Logit-Skala der Kinder
# ---------------------------------------------------------------------
# Sobald Pilotdaten vorliegen (Rasch-Kalibrierung der Items an Kindern),
# laesst sich jede DMT-Item-Schwierigkeit in die obige Skala uebersetzen:
#   b_kind = (b_logit - mean(theta_kinder)) / sd(theta_kinder)
# Dann kann man die vorhandenen Items (z.B. K06-K24) in die Bins einsortieren
# und mit der Spalte "Items_noetig" vergleichen.
