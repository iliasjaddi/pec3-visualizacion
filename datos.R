# Datos de la visualización de la PEC3
# Genera docs/datos.js a partir de data/hotel_bookings.csv
# Limpieza: la misma del notebook hotel_bookings.R de la asignatura

library(jsonlite)

x <- read.csv("data/hotel_bookings.csv", stringsAsFactors = FALSE)
x <- x[x$adults < 5, ]
x$children[is.na(x$children)] <- 0
x <- x[x$children < 5 & x$babies < 5, ]
x <- x[x$adr > 0 & x$adr < 1000, ]
x <- x[(x$stays_in_week_nights + x$stays_in_weekend_nights) > 0 &
       (x$adults + x$children + x$babies) > 0, ]

meses <- month.name
x$mes <- match(x$arrival_date_month, meses)
tramos <- c("0-7", "8-30", "31-90", "91-180", "Más de 180")
x$tramo <- cut(x$lead_time, c(-1, 7, 30, 90, 180, Inf), labels = tramos)

# Reservas comparables: 2 adultos sin niños, habitación reservada tipo A
pareja <- x$adults == 2 & x$children == 0 & x$babies == 0 & x$reserved_room_type == "A"

# 1. Precio mediano por mes y hotel (reservas no canceladas)
a <- x[pareja & x$is_canceled == 0, ]
mensual <- aggregate(adr ~ hotel + mes, data = a, FUN = median)
mensual$n <- aggregate(adr ~ hotel + mes, data = a, FUN = length)$adr

# 2 y 3. Resort, llegadas en julio y agosto, por antelación y segmento
r <- x[pareja & x$hotel == "Resort Hotel" & x$mes %in% c(7, 8), ]
segmentos <- list("Todos" = unique(r$market_segment),
                  "Agencia online" = "Online TA",
                  "Directo" = "Direct",
                  "Touroperador" = "Offline TA/TO")

por_tramo <- function(s) {
  d <- r[r$market_segment %in% s, ]
  ok <- d[d$is_canceled == 0, ]
  data.frame(tramo = tramos,
             precio = sapply(tramos, function(t) median(ok$adr[ok$tramo == t])),
             n_precio = sapply(tramos, function(t) sum(ok$tramo == t)),
             cancel = sapply(tramos, function(t) round(100 * mean(d$is_canceled[d$tramo == t]), 1)),
             n_cancel = sapply(tramos, function(t) sum(d$tramo == t)),
             row.names = NULL)
}
antelacion <- lapply(segmentos, por_tramo)

# Comprobaciones citadas en el texto
ok <- r[r$is_canceled == 0 & r$market_segment == "Online TA", ]
cat("Agencia online por año:\n")
print(round(tapply(ok$adr, list(ok$arrival_date_year, ok$tramo), median)))
d <- r[!duplicated(r[, 1:32]) & r$is_canceled == 0, ]
cat("Sin filas duplicadas:\n"); print(round(tapply(d$adr, d$tramo, median)))
cat("Peso de touroperadores por tramo (%):\n")
o <- r[r$is_canceled == 0, ]
print(round(100 * tapply(o$market_segment == "Offline TA/TO", o$tramo, mean)))
cat("Reservas limpias:", nrow(x), "\n")

writeLines(paste0("const DATOS = ",
                  toJSON(list(mensual = mensual, antelacion = antelacion),
                         dataframe = "rows", auto_unbox = TRUE, digits = 4),
                  ";"),
           "docs/datos.js")
