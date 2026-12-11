




set.seed(20261204)

N <- 100     # sinapsi per esperimento
B <- 5000    # repliche per condizione

dadi_pre  <- c(4, 6, 8, 10, 12, 20)
dado_post <- 10
compiti   <- c(Facile = 12, Medio = 8, Difficile = 6)   # soglie di saturazione

# Una singola simulazione: N sinapsi indipendenti
esperimento <- function(dado_pre, saturazione) {
  pre  <- sample.int(dado_pre,  N, replace = TRUE)
  post <- sample.int(dado_post, N, replace = TRUE)
  sum(pre >= post & pre <= saturazione)
}

# Probabilita' teorica di successo di una sinapsi
teorica <- function(dado_pre, saturazione) {
  x <- seq_len(dado_pre)
  mean((pmin(x, dado_post) / dado_post) * (x <= saturazione))
}

# Tutte le combinazioni dado x compito
griglia <- expand.grid(pre = dadi_pre, compito = names(compiti),
                       stringsAsFactors = FALSE)

statistiche <- do.call(rbind, lapply(seq_len(nrow(griglia)), function(j) {
  d <- griglia$pre[j]
  s <- compiti[[griglia$compito[j]]]
  x <- replicate(B, esperimento(d, s))
  data.frame(
    compito = griglia$compito[j],
    pre     = d,
    teorica = N * teorica(d, s),
    media   = mean(x),
    sd      = sd(x),
    q025    = quantile(x, 0.025, names = FALSE),
    q975    = quantile(x, 0.975, names = FALSE)
  )
}))

print(format(statistiche, digits = 3), row.names = FALSE)

# Grafico
medie <- matrix(statistiche$media, nrow = length(dadi_pre),
                dimnames = list(paste0("D", dadi_pre), names(compiti)))
colori <- c("darkgreen", "orange", "red")

matplot(seq_along(dadi_pre), medie, type = "b", pch = 19, lty = 1, lwd = 2,
        col = colori, xaxt = "n", ylim = c(0, 70),
        xlab = "Dado presinaptico (attivazione)",
        ylab = "Sinapsi efficaci su 100",
        main = "U rovesciata e difficolta' del compito")
axis(1, at = seq_along(dadi_pre), labels = rownames(medie))
legend("topleft", legend = names(compiti), col = colori,
       lwd = 2, pch = 19, bty = "n")

# Barre: intervallo che contiene il 95% degli esperimenti
for (k in seq_along(compiti)) {
  r <- statistiche[statistiche$compito == names(compiti)[k], ]
  arrows(seq_along(dadi_pre), r$q025, seq_along(dadi_pre), r$q975,
         angle = 90, code = 3, length = 0.04, col = colori[k])
}



