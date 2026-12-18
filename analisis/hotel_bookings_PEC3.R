# ==============================================================================
# TITLE: Visual analytics of hotel bookings data
# AUTHOR: Julià Minguillón
# DATE: September 2026
# ==============================================================================

# NOTE: this tutorial uses R + RStudio + some R packages to show the potential
# of using data visualization for inspecting and analyzing a data set. 
# We strongly recommend you to explore the following links to install software:
# 1) RStudio: https://posit.co/downloads/
# 2) ggplot2: https://ggplot2.tidyverse.org/
# 3) extensions: https://exts.ggplot2.tidyverse.org/gallery/

# ------------------------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------------------------

library("ggplot2")
library("ggstatsplot")
library("marimekko")
library("fitdistrplus")
library("MASS")
library("survival")
library("tidyverse")
library("lubridate")
library("countrycode")

# ------------------------------------------------------------------------------
# 2. DATA LOADING AND DIMENSIONS (N x M)
# ------------------------------------------------------------------------------

# We read the dataset in CSV format, with 119,390 rows and 32 columns:
x <- read.csv("hotel_bookings.csv", stringsAsFactors = TRUE)
dim(x)

# ------------------------------------------------------------------------------
# 3. DATA CLEANSING & NUMERICAL VARIABLES
# ------------------------------------------------------------------------------

# First, we'll inspect the data using the summary() function included in R:
summary(x)

# Some unexpected (outliers?) values for several variables can be observed.
# For instance:
# 1) A maximum of 55 in 'adults'
# 2) A maximum of 10 in 'children' (including also missing values)
# 3) A maximum of 10 in 'babies'
# 4) Negative values in the average daily rate ('adr') or very high

# Let's visualize the histogram of the variable 'adults' using ggplot2:
g=ggplot(data = x, aes(x = adults)) +
  geom_histogram(binwidth = 1, colour = "black", fill = "lightgray") +
  theme_light() +
  labs(title = "Distribution of Adults per Booking", x = "Number of Adults", y = "Count")
print(g)

# To analyze extreme values, we can map sorted observations to an index sequence:
g=ggplot(data = data.frame(index = 1:nrow(x), adults = sort(x$adults)), aes(x = index, y = adults)) +
  geom_point(alpha = 0.5, color = "darkblue") +
  theme_light() +
  labs(title = "Sorted Values of Adults", x = "Sorted Index", y = "Number of Adults")
print(g)

# Since this is an integer variable, we can use table() to see precise values:
table(x$adults, useNA="always")

# Remove all rows with reservations for 5 or more adults:
x <- x[x$adults < 5, ]

# Repeat this process with variables 'children' and 'babies' (Threshold < 5)
table(x$children, useNA = "always")
table(x$babies, useNA = "always")

# Replace NAs in children early so filtering doesn't drop them inadvertently
x[is.na(x$children),'children'] <- 0

# Filter out values 5 or greater
x <- x[x$children < 5 & x$babies < 5, ]

# Plot sorted values for 'adr' (average daily rate) using ggplot2:
g=ggplot(data = data.frame(index = 1:nrow(x), adr = sort(x$adr)), aes(x = index, y = adr)) +
  geom_point(alpha = 0.3, color = "darkred") +
  theme_light() +
  labs(title = "Sorted Average Daily Rate (ADR)", x = "Sorted Index", y = "ADR")
print(g)

# Eliminate extreme outliers and unexplained negative values and free stays (0):
x <- x[x$adr > 0 & x$adr < 1000, ]

# Improve the ADR histogram graph (Adequate titles, axis, etc.)
g=ggplot(data = x, aes(x = adr)) + 
  geom_histogram(bins = 60, colour = "white", fill = "steelblue") +
  theme_minimal() +
  labs(
    title = "Distribution of Average Daily Rate (ADR)",
    subtitle = "Cleaned dataset excluding outliers above $1,000",
    x = "Average Daily Rate (Euro)",
    y = "Number of Bookings"
  ) +
  scale_x_continuous(labels = scales::dollar_format(prefix = "€"))
print(g)

# Apply standard operational filters to clean remaining operational noise,
# we remove reservations with no people or for zero days:
x <- x[(x$stays_in_week_nights + x$stays_in_weekend_nights) > 0 & 
       (x$adults + x$children + x$babies) > 0, ]

# Estimate the distribution parameters visually, which are the nearest
# candidates?:
descdist(x$adr, boot = 1000)

fit_weibull <- fitdist(x$adr, "weibull")
fit_gamma <- fitdist(x$adr, "gamma")
fit_lognormal <- fitdist(x$adr, "lnorm")

denscomp(list(fit_weibull, fit_gamma, fit_lognormal), main = "Histogram and Theoretical Densities", plotstyle = "ggplot", breaks=100)

cdfcomp(list(fit_weibull, fit_gamma, fit_lognormal), main = "Histogram and Theoretical Densities", plotstyle = "ggplot", breaks=100)

# which distribution fits better?
gofstat(list(fit_weibull, fit_gamma, fit_lognormal), 
         fitnames = c("Weibull", "Gamma", "Lognormal"))
         
# ------------------------------------------------------------------------------
# 4. CATEGORICAL VARIABLES
# ------------------------------------------------------------------------------

# Compare cost distribution between City Hotels and Resorts:
g=ggplot(data = x, aes(x = adr, fill = hotel)) + 
  geom_histogram(bins = 50, colour = "black", alpha = 0.7, position = "identity") +
  theme_light() +
  labs(title = "ADR Distribution by Hotel Type", x = "ADR", y = "Count")
print(g)

# Using a violin plot to see density detail alongside boxplot quartiles:
g=ggplot(data = x, aes(x = hotel, y = adr, fill = hotel)) + 
  geom_violin(alpha = 0.5) + 
  geom_boxplot(width = .1, outliers = FALSE) +
  coord_flip() + 
  theme_light() +
  labs(title = "ADR Density Comparison", x = "Hotel Type", y = "ADR")
print(g)

# Automated comparative statistical analysis with ggstatsplot, are 
# there differences in price depending on hotel type?
# Ask an AI how to interpret the results, is there a significant 
# difference between hotel types? 
g=ggbetweenstats(data = x, x = hotel, y = adr, type="nonparametric")
print(g)

# Focus on high-volume tourist origins (countries with at least 1000 bookings)
# NOTE: xx is used as a subset of x, but this naming convention is not
# recommended
# NOTE: some countries are not recognized

x$country=as.character(x$country)

sapply(names(table(x$country)),function(x) { 
  countrycode(x, origin="iso3c", destination="country.name.en")})

x[x$country=="CN",'country']="CHN"
x[x$country=="TMP",'country']="TLS"
x[x$country=="NULL",'country']=NA 

x$country=as.character(droplevels(as.factor(x$country)))

xx <- x %>% group_by(country) %>% mutate(pais = n()) %>% filter(pais >= 1000)
xx$country <- factor(xx$country)

g=ggplot(data = xx, aes(x = reorder(country, -pais))) + 
  geom_bar(stat = "count", aes(fill = hotel)) +
  theme_light() + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  labs(title = "Top Origin Countries (>100 bookings)", x = "Country", y = "Count")
print(g)

# Are there differences in cancellation rates between residents 
# of Portugal (PRT) and the rest? some NAs arise!
x <- x %>% mutate(is_local = 
                  ifelse(country == "PRT", "Portugal Resident", "International"))

g=ggplot(data = x, aes(x = is_local, fill = as.factor(is_canceled))) +
  geom_bar(position = "fill") +
  theme_light() +
  labs(title = "Cancellation Proportions: Local vs International", x = "Guest Origin", y = "Proportion", fill = "Canceled (1=Yes)") +
  scale_y_continuous(labels = scales::percent)
print(g)

# Check relationship between cancellation and hotel types using a marimekko chart:
x$is_canceled <- as.factor(x$is_canceled)

g=ggplot(data = x) + 
  geom_marimekko(aes(fill = hotel),
                 formula = ~ hotel | is_canceled) +
  theme_marimekko() +
  labs(title = "Marimekko Plot: Cancellation by Hotel Type")
print(g)

# Which other type of graph could be used to represent this data?
# A 100% stacked bar chart alternative for clear percentage view
g=ggplot(data = x, aes(x = hotel, fill = is_canceled)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "Proportional Cancellation Rate by Hotel Type", x = "Hotel Type", y = "Percentage", fill = "Canceled") +
  scale_y_continuous(labels = scales::percent)
print(g)

# Visualizing cancellation trends by high-volume country (>1000 bookings):
g=ggplot(data = xx) + 
  geom_marimekko(aes(fill = is_canceled),
                 formula = ~ country | is_canceled) +
  theme_marimekko() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  labs(title = "Marimekko: Cancellation by Country")
print(g)

# Improve the previous graph to make it more understandable
country_rates <- xx %>% 
  group_by(country) %>% 
  summarise(cancel_rate = mean(is_canceled == 1), count = n()) %>%
  arrange(-cancel_rate)

xx$country <- factor(xx$country, levels = country_rates$country)

g=ggplot(data = xx) + 
  geom_marimekko(aes(fill = is_canceled),
                 formula = ~ country | is_canceled) +
  geom_marimekko_label(aes(label = paste0(round(after_stat(.proportion) * 100, 1), "%"))) +
  theme_marimekko() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  labs(title = "Sorted Marimekko: Countries Ordered by Cancellation Rate", 
       x = "Country Origin", fill = "Canceled Status")
print(g)

# ------------------------------------------------------------------------------
# 5. TIME-SERIES TRENDS
# ------------------------------------------------------------------------------
# Convert date components into a single timeline using lubridate:
x$dia <- as_date(paste0(x$arrival_date_year, '-', x$arrival_date_month, '-', x$arrival_date_day_of_month))

g=ggplot(data = x, aes(x = dia, color = as.factor(arrival_date_year))) + 
  geom_freqpoly(binwidth = 1) + 
  scale_color_manual(values = c("2015" = "tomato", "2016" = "mediumseagreen", "2017" = "royalblue")) + 
  theme_light() + 
  labs(title = "Daily Booking Arrivals Over Time", x = "Arrival Date", y = "Daily Total", color = "Year")
print(g)

# Improve and split the above graph by hotel type or country of origin:
g=ggplot(data = x, aes(x = dia, color = hotel)) + 
  geom_freqpoly(binwidth = 7) + # Grouped by week for smoother trends
  facet_wrap(~hotel, ncol = 1, scales = "free_y") +
  theme_minimal() + 
  labs(title = "Weekly Arrival Trends Split by Hotel Type", x = "Arrival Date", y = "Weekly Volume") +
  theme(legend.position = "none")
print(g)

# Locating peak volume dates:
max(table(x$dia))
which.max(table(x$dia))
sort(table(x$dia), decreasing = T)[1:10]

# ------------------------------------------------------------------------------
# 6. FEATURE ENGINEERING: RULE-BASED CLASSIFICATION
# ------------------------------------------------------------------------------

# NOTE: stays_in_week_nights and stays_in_weekend_nights are not reliable
x$durada <- x$stays_in_week_nights + x$stays_in_weekend_nights
x$durada_OK=ifelse(x$durada<8,x$durada,"8+")

# 1=Monday, 2=Tuesday, ..., 7=Sunday
x$wdia=wday(x$dia, week_start=1, label=T)

# Relationship between length of stay, type of hotel and day of the week 
g=ggplot(x, aes(x=wdia))+
  geom_histogram(stat="count", alpha=0.8, aes(color=hotel))+facet_grid(hotel ~ durada_OK)
print(g)

g=ggplot(x, aes(x=durada_OK))+
  geom_histogram(stat="count", alpha=0.8, aes(color=hotel))+facet_grid(hotel ~ wdia)
print(g)

# type of stay
x$tipo <- "unknown"
x$tipo[wday(x$dia, week_start=7) %in% c(1,2,3,4,5) & 
       wday(x$dia, week_start=7)-1+x$durada <= 5] <- "work"
x$tipo[wday(x$dia, week_start=7) %in% c(5,6,7) & 
       wday(x$dia, week_start=7)-1+x$durada-4 <= 4] <- "weekend"
x$tipo[wday(x$dia, week_start=7) %in% c(1,7) &
       x$durada==7] <- "1 week package"
x$tipo[x$durada > 7] <- "vacation"

table(x$tipo)

# other possible variations:
#
# traveling with or without kids / time of year
# country of origin, EU vs World

# ------------------------------------------------------------------------------

# FINAL NOTE: Students should explore adding demographic or economic data
# to complete their own stories. Reference primary workflow design papers 
# can be found here:
# https://ieeexplore.ieee.org/stamp/stamp.jsp?arnumber=10891192

# ==============================================================================
# 7. PEC3 - PREGUNTAS INICIALES, HIPOTESIS Y CONTRASTE
# ==============================================================================
# Esta seccion se anade al notebook original. Se ejecuta DESPUES de todo lo
# anterior, porque reutiliza el data frame 'x' ya limpio.

# ------------------------------------------------------------------------------
# 7.1. Preguntas iniciales e hipotesis (propuestas: ajustar a las propias)
# ------------------------------------------------------------------------------
# P1. Cancelan mas las reservas hechas con mucha antelacion (lead_time)?
#     Hipotesis: si, hay mas tiempo para que cambien los planes.
# P2. Cancelan mas los clientes portugueses que los extranjeros?
#     Hipotesis: no, viajan mas cerca y planifican mejor.
# P3. Cuanto sube el precio (ADR) en verano y es igual en el hotel de ciudad
#     que en el resort?
#     Hipotesis: sube en ambos, pero mas en el resort.

# Variable numerica de cancelacion (is_canceled se convirtio a factor antes)
x$cancel <- as.numeric(as.character(x$is_canceled))

# ------------------------------------------------------------------------------
# 7.2. P1: cancelacion segun antelacion de la reserva
# ------------------------------------------------------------------------------
x$lead_tramo <- cut(x$lead_time,
                    breaks = c(-1, 7, 30, 90, 180, 365, Inf),
                    labels = c("0-7", "8-30", "31-90", "91-180", "181-365", ">365"))

tasa_lead <- x %>%
  group_by(lead_tramo) %>%
  summarise(tasa = mean(cancel), n = n(), .groups = "drop")
print(tasa_lead)

g <- ggplot(tasa_lead, aes(x = lead_tramo, y = tasa)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = scales::percent(tasa, accuracy = 0.1)), vjust = -0.4) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.8)) +
  theme_minimal() +
  labs(title = "Cancellation rate by booking lead time",
       subtitle = "The earlier the booking, the more likely it is cancelled",
       x = "Lead time (days between booking and arrival)",
       y = "Cancellation rate")
print(g)

# Validacion: se mantiene dentro de cada hotel?
tasa_lead_hotel <- x %>%
  group_by(hotel, lead_tramo) %>%
  summarise(tasa = mean(cancel), n = n(), .groups = "drop")

g <- ggplot(tasa_lead_hotel, aes(x = lead_tramo, y = tasa, fill = hotel)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  labs(title = "Cancellation rate by lead time and hotel",
       x = "Lead time (days)", y = "Cancellation rate")
print(g)

# ------------------------------------------------------------------------------
# 7.3. P2: portugueses frente a extranjeros, y el efecto del deposito
# ------------------------------------------------------------------------------
# 'is_local' se creo en la seccion 4 (NA si el pais es desconocido)
tasa_local <- x %>%
  filter(!is.na(is_local)) %>%
  group_by(is_local) %>%
  summarise(tasa = mean(cancel), n = n(), .groups = "drop")
print(tasa_local)

# El deposito no reembolsable: casi todas se cancelan?
tasa_deposito <- x %>%
  filter(!is.na(is_local)) %>%
  group_by(deposit_type) %>%
  summarise(tasa = mean(cancel), n = n(), .groups = "drop")
print(tasa_deposito)

# Quien tiene depositos no reembolsables?
print(prop.table(table(x$deposit_type, x$is_local), margin = 1))
print(table(x$hotel, x$deposit_type))

# Comparacion local/internacional separando por tipo de deposito
tasa_local_dep <- x %>%
  filter(!is.na(is_local)) %>%
  group_by(is_local, deposit_type) %>%
  summarise(tasa = mean(cancel), n = n(), .groups = "drop")
print(tasa_local_dep)

g <- ggplot(tasa_local_dep, aes(x = deposit_type, y = tasa, fill = is_local)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = paste0(scales::percent(tasa, accuracy = 1), "\n(n=", n, ")")),
            position = position_dodge(width = 0.9), vjust = -0.2, size = 3) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1.15)) +
  theme_minimal() +
  labs(title = "Cancellation rate: guest origin and deposit type",
       subtitle = "Non-refundable bookings are almost all Portuguese, and almost all cancelled",
       x = "Deposit type", y = "Cancellation rate", fill = "Guest origin")
print(g)

# ------------------------------------------------------------------------------
# 7.4. P3: precio (ADR) por mes y hotel
# ------------------------------------------------------------------------------
x$mes <- factor(x$arrival_date_month, levels = month.name)

adr_mes <- x %>%
  group_by(hotel, mes) %>%
  summarise(adr_mediano = median(adr), n = n(), .groups = "drop")
print(adr_mes)

g <- ggplot(adr_mes, aes(x = mes, y = adr_mediano, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Median ADR by month and hotel",
       subtitle = "The resort lives off the summer; the city hotel is flatter",
       x = "Arrival month", y = "Median ADR (EUR)", colour = "Hotel")
print(g)

# ------------------------------------------------------------------------------
# 7.5. Tabla de insights
# ------------------------------------------------------------------------------
tabla_insights <- tribble(
  ~`Posible insight`, ~`Evidencia que lo sustenta`, ~`Limitaciones o interpretaciones alternativas`, ~`Decision y justificacion`,
  "1. Cuanto antes se reserva, mas probable es cancelar",
  "Tasa de cancelacion del 9,7% (0-7 dias) al 68% (>365 dias), creciente en todos los tramos (grafico 7.2)",
  "Puede mezclarse con grupos y depositos no reembolsables; hay que comprobar que se mantiene por hotel y tipo de deposito",
  "Candidato fuerte, claro y accionable; falta validar por segmentos",
  "2. Los portugueses cancelan mucho mas que los extranjeros (58% frente a 24%), pero la diferencia se concentra en grupos y agencias tradicionales",
  "Barras 100% por origen (seccion 4) y desglose por deposito (7.3): Non Refund = 99,4% de cancelacion y 97% portugueses. Solo con No Deposit: grupos 58% frente a 1,8% y Offline TA/TO 46% frente a 1,2%; en reserva individual la brecha baja a 10-15 puntos (Online TA 46% frente a 34%, Direct 21% frente a 11%)",
  "Es una asociacion, no una causa. Non Refund es una variable derivada de los pagos (paper) y el pais a veces solo se conoce en el check-in; pueden ser bloqueos de agencias liberados, reservas duplicadas o registro de datos; solo hay dos hoteles",
  "Seleccionado: da un giro narrativo (la nacionalidad no explica el exceso, el canal si) y se sustenta con varios segmentos; el insight 1 queda como alternativa y el 3 como plan B visual",
  "3. El resort vive del verano; la ciudad no",
  "ADR mediano del resort de 46-60 EUR en invierno a 153 (julio) y 189 EUR (agosto); la ciudad entre 80 y 120 EUR (grafico 7.4)",
  "La mediana no pondera por ocupacion; solo dos anios completos; falta mirar el volumen de reservas por mes",
  "Alternativa visual, menos sorprendente; se puede combinar con familias en verano"
)
print(tabla_insights)
View(tabla_insights)

# ------------------------------------------------------------------------------
# 7.6. Revision de expectativas
# ------------------------------------------------------------------------------
# P1: confirmada. P2: contradicha y matizada: la diferencia entre portugueses y extranjeros se concentra en grupos y agencias tradicionales.
# P3: confirmada y matizada (pico de la ciudad en primavera; caida brusca del
# resort en septiembre).
