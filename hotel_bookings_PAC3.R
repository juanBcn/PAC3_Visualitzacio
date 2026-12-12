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


# ==============================================================================
# 0. PREGUNTES INICIALS (escrites abans de l'exploració, 12/12/2026)
# ==============================================================================
# P1. Antelació, preu i cancel·lació: canvia l'efecte de reservar amb molta
#     antelació (lead_time) o del preu (adr) sobre les cancel·lacions segons el
#     canal de venda o si l'hotel és urbà o de vacances?
#     Hipòtesi: pesa més en reserves flexibles o fetes per intermediaris i amb
#     molta antelació que en estades corporatives o d'última hora.
#
# P2. Estabilitat dels segments de clients: els grups o perfils d'hostes que
#     apareixen als dashboards de l'article de Ramos et al. es mantenen semblants
#     cada any o canvien molt segons l'hotel i l'època?
#     Hipòtesi: crec que sí que es mantenen, però és una intuïció.
#
# P3. En quins mesos s'omple més cada hotel, de quins països venen més hostes i
#     quant sol costar la nit (adr) en un hotel urbà davant d'un de vacances?
#     Hipòtesi: l'hotel de vacances puja molt a l'estiu i amb estades més
#     llargues, mentre que l'urbà té un ritme més repartit durant l'any i depèn
#     més d'escapades curtes.
#
# Reformulacions abans d'analitzar (per fer-les contrastables):
# - P1: "canal" s'analitza amb market_segment (distingeix agència en línia,
#   turoperador, grups, directa i empresa). El preu es mira en termes relatius
#   (adr / mediana de l'hotel en aquell mes i any), perquè l'adr absolut
#   barreja preu i temporada.
# - P2: els clústers de l'article no són reproduïbles (Power BI, sense detall).
#   Es defineixen els perfils amb market_segment, customer_type i country i es
#   comparen PERÍODES EQUIVALENTS: només 2016 és complet (dades de 07/2015 a
#   08/2017).
# - P3: no coneixem la capacitat dels hotels, de manera que "omplir-se" es
#   mesura amb arribades NO cancel·lades, i en mitjana per mes i any (juliol i
#   agost apareixen tres anys a les dades; la resta de mesos, dos).
# ==============================================================================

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
  labs(title = "Top Origin Countries (>= 1000 bookings)", x = "Country", y = "Count")  # corregit: el filtre és >= 1000, no > 100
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
  geom_bar(alpha=0.8, aes(color=hotel))+facet_grid(hotel ~ durada_OK)  # corregit: geom_histogram(stat="count") està obsolet
print(g)

g=ggplot(x, aes(x=durada_OK))+
  geom_bar(alpha=0.8, aes(color=hotel))+facet_grid(hotel ~ wdia)  # corregit: geom_histogram(stat="count") està obsolet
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
# 7. EXPLORACIÓ PRÒPIA: CONTRAST DE LES PREGUNTES INICIALS
# ==============================================================================
# Cada gràfic d'aquesta secció es mostra i es desa com a PNG a la carpeta
# "grafics/". Són les versions en R de tots els gràfics de la visualització
# final; la pàgina web els redibuixa amb les mateixes dades (secció 9).
dir.create("grafics", showWarnings = FALSE)
desa <- function(g, nom) {
  print(g)
  ggsave(file.path("grafics", paste0(nom, ".png")), g, width = 9, height = 5.5, dpi = 150, bg = "white")
}
# Mateixos colors que la pàgina web: blau atzulejo (Lisboa), ocre (Algarve)
pal_hotel <- c("City Hotel" = "#1f4fbf", "Resort Hotel" = "#d98a12")
pal_seg   <- c("Online TA" = "#d93a22", "Offline TA/TO" = "#7d8ca3", "Groups" = "#9b7bb8",
               "Direct" = "#3c9a8f", "Corporate" = "#c08a5b")

# Nota: a la secció 4 is_canceled s'ha convertit en factor; aquí en fem una
# versió numèrica (0/1) per poder calcular taxes amb mean().
x$canc <- as.numeric(as.character(x$is_canceled))
x$mes  <- month(x$dia)
x$lt5  <- cut(x$lead_time, c(-1, 7, 30, 90, 180, 1000),
              labels = c("0-7", "8-30", "31-90", "91-180", ">180"))

# ------------------------------------------------------------------------------
# 7.1 Validació prèvia: el tipus de dipòsit
# ------------------------------------------------------------------------------
# Observació inesperada: les reserves "Non Refund" (pagament >= cost total de
# l'estada) es cancel·len gairebé totes.
x %>% group_by(deposit_type) %>%
  summarise(n = n(), taxa_canc = mean(canc), lead_time_mediana = median(lead_time))

# Qui són? Gairebé totes són grups i turoperadors amb país PRT:
x %>% filter(deposit_type == "Non Refund") %>%
  count(market_segment, country, sort = TRUE) %>% mutate(pct = n / sum(n)) %>% head(5)

g <- ggplot(x %>% group_by(deposit_type) %>% summarise(taxa = mean(canc), n = n()),
            aes(x = reorder(deposit_type, taxa), y = taxa,
                fill = deposit_type == "Non Refund")) +
  geom_col() + coord_flip() +
  geom_text(aes(label = paste0(round(100 * taxa, 1), "% (n=", n, ")")), hjust = -0.1) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1.2)) +
  scale_fill_manual(values = c("grey70", "firebrick"), guide = "none") +
  theme_minimal() +
  labs(title = "Taxa de cancel·lació segons el tipus de dipòsit",
       x = "deposit_type", y = "Taxa de cancel·lació")
desa(g, "01_diposit")

# Què diu l'article (Antonio et al., 2019, taula 1): deposit_type es calcula
# a partir dels pagaments registrats abans de l'arribada o la cancel·lació; si
# el pagament >= cost total de l'estada -> "Non Refund". L'article NO explica
# per què gairebé totes estan cancel·lades. Busquem pistes:
nr <- x %>% filter(deposit_type == "Non Refund")
# (a) Arriben en paquets? mateixa agència, mateix dia d'arribada i mateixa antelació
paquets <- nr %>% count(agent, dia, lead_time)
sum(paquets$n[paquets$n >= 10]) / nrow(nr)       # ~96% en paquets de >= 10
# (b) Peticions especials: Non Refund vs No Deposit
x %>% group_by(deposit_type) %>% summarise(sense_peticions = mean(total_of_special_requests == 0))
# (c) Cancel·lades en massa el mateix dia
nr %>% count(reservation_status_date, sort = TRUE) %>% head(3)

# Interpretació: no sembla un comportament de clients sinó una manera de
# registrar blocs d'habitacions (grups/turoperadors) que després s'alliberen.
# Decisió: les excloem de l'anàlisi de cancel·lacions (y) i ho declarem com a
# limitació. Efecte: la cancel·lació de l'hotel urbà passa del 42% al 31%.
y <- x %>% filter(deposit_type != "Non Refund")
x %>% group_by(hotel) %>% summarise(tot = mean(canc))
y %>% group_by(hotel) %>% summarise(sense_NR = mean(canc))

# ------------------------------------------------------------------------------
# 7.2 P1: antelació x canal x hotel
# ------------------------------------------------------------------------------
seg5 <- c("Online TA", "Offline TA/TO", "Groups", "Direct", "Corporate")

taula_lt <- y %>% filter(market_segment %in% seg5) %>%
  group_by(hotel, market_segment, lt5) %>%
  summarise(n = n(), taxa = mean(canc), .groups = "drop")

g <- ggplot(taula_lt %>% filter(n >= 50),
            aes(x = lt5, y = taxa, colour = market_segment, group = market_segment)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  facet_wrap(~hotel) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = pal_seg) +
  theme_minimal() +
  labs(title = "Cancel·lació segons antelació i canal (sense reserves Non Refund)",
       x = "Dies d'antelació", y = "Taxa de cancel·lació", colour = "Segment")
desa(g, "04_antelacio_canal")

# Gràfic de la capçalera: només l'agència en línia, els dos hotels
g <- ggplot(taula_lt %>% filter(market_segment == "Online TA"),
            aes(x = lt5, y = taxa, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1.4) + geom_point(size = 3) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.6)) +
  scale_colour_manual(values = pal_hotel) +
  theme_minimal() +
  labs(title = "A l'agència en línia, la cancel·lació creix amb l'antelació",
       subtitle = "Reserves Online TA, sense Non Refund",
       x = "Dies d'antelació", y = "Taxa de cancel·lació", colour = "Hotel")
desa(g, "00_capcalera")

# Robustesa 1: el patró de l'agència en línia es repeteix cada any?
y %>% filter(market_segment == "Online TA") %>%
  group_by(arrival_date_year, lt5) %>% summarise(taxa = round(mean(canc), 2), .groups = "drop") %>%
  pivot_wider(names_from = lt5, values_from = taxa)

# Robustesa 2: preu relatiu (adr respecte a la mediana de l'hotel aquell mes i any)
y <- y %>% group_by(hotel, arrival_date_year, mes) %>%
  mutate(adr_rel = adr / median(adr)) %>% ungroup()
y$adr_bin <- cut(y$adr_rel, c(0, 0.8, 1, 1.2, 10), labels = c("<0.8", "0.8-1", "1-1.2", ">1.2"))

y %>% filter(market_segment %in% seg5) %>%
  group_by(market_segment, adr_bin) %>% summarise(taxa = round(mean(canc), 2), .groups = "drop") %>%
  pivot_wider(names_from = adr_bin, values_from = taxa)
# -> el preu relatiu gairebé no canvia la cancel·lació (pocs punts).

# Robustesa 3: model logístic amb interacció segment x antelació
m <- glm(canc ~ hotel + market_segment * log1p(lead_time) + adr_rel +
           factor(mes) + total_of_special_requests,
         data = y %>% filter(market_segment %in% seg5) %>% droplevels(),
         family = binomial)
round(summary(m)$coefficients[grep("lead|adr_rel|hotel|special", rownames(summary(m)$coefficients)), ], 3)
# -> la interacció Offline TA/TO x antelació és clarament negativa (pendent molt
#    més pla) i la d'Online TA és lleugerament positiva: l'antelació "pesa" molt
#    més en l'agència en línia.

# ------------------------------------------------------------------------------
# 7.3 P2: estabilitat dels segments en períodes equivalents
# ------------------------------------------------------------------------------
# Juliol-agost dels tres anys
x %>% filter(mes %in% 7:8) %>% count(hotel, arrival_date_year, market_segment) %>%
  group_by(hotel, arrival_date_year) %>% mutate(pct = round(100 * n / sum(n))) %>%
  select(-n) %>% pivot_wider(names_from = market_segment, values_from = pct, values_fill = 0)

# Gener-juny 2016 vs 2017
x %>% filter(mes %in% 1:6, arrival_date_year %in% 2016:2017) %>%
  count(hotel, arrival_date_year, market_segment) %>%
  group_by(hotel, arrival_date_year) %>% mutate(pct = round(100 * n / sum(n))) %>%
  select(-n) %>% pivot_wider(names_from = market_segment, values_from = pct, values_fill = 0)

ota <- bind_rows(
  x %>% filter(mes %in% 7:8) %>% group_by(hotel, periode = paste("Jul-Ago", arrival_date_year)) %>%
    summarise(pct_ota = mean(market_segment == "Online TA"), .groups = "drop"),
  x %>% filter(mes %in% 1:6, arrival_date_year > 2015) %>%
    group_by(hotel, periode = paste("Gen-Jun", arrival_date_year)) %>%
    summarise(pct_ota = mean(market_segment == "Online TA"), .groups = "drop"))

g <- ggplot(ota, aes(x = periode, y = pct_ota, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) + geom_point(size = 3) +
  facet_wrap(~substr(periode, 1, 7), scales = "free_x") +
  scale_colour_manual(values = pal_hotel) +
  scale_y_continuous(labels = scales::percent) + theme_minimal() +
  labs(title = "Pes de l'agència en línia en períodes equivalents",
       x = NULL, y = "% de reserves", colour = "Hotel")
desa(g, "05_pes_agencia_linia")
# -> els segments NO són estables: l'agència en línia guanya pes cada any.

# ------------------------------------------------------------------------------
# 7.4 P3: estacionalitat, preu i origen per hotel
# ------------------------------------------------------------------------------
ok <- x %>% filter(canc == 0)
anys_mes <- x %>% distinct(arrival_date_year, mes) %>% count(mes, name = "n_anys")
mensual <- ok %>% group_by(hotel, mes) %>%
  summarise(n = n(), adr = mean(adr), durada = mean(durada), .groups = "drop") %>%
  left_join(anys_mes, by = "mes") %>% mutate(arribades = n / n_anys)

g <- ggplot(mensual, aes(x = factor(mes), y = arribades, fill = hotel)) +
  geom_col(position = "dodge") + theme_minimal() + scale_fill_manual(values = pal_hotel) +
  labs(title = "Arribades mitjanes per mes (reserves no cancel·lades)",
       x = "Mes", y = "Arribades / mes", fill = "Hotel")
desa(g, "02a_arribades_mes")

g <- ggplot(mensual, aes(x = mes, y = adr, colour = hotel)) +
  geom_line(linewidth = 1) + geom_point() + scale_x_continuous(breaks = 1:12) +
  scale_colour_manual(values = pal_hotel) +
  theme_minimal() + labs(title = "Preu mitjà per nit (ADR) per mes", x = "Mes", y = "ADR (€)", colour = "Hotel")
desa(g, "02c_preu_mes")

mensual %>% group_by(hotel) %>%
  summarise(ratio_arribades = max(arribades) / min(arribades), ratio_adr = max(adr) / min(adr))

ok %>% filter(!is.na(country)) %>% count(hotel, country) %>%
  group_by(hotel) %>% mutate(pct = round(100 * n / sum(n), 1)) %>% slice_max(n, n = 5)

# Advertiment sobre el país (article de N. Antonio et al.): la nacionalitat sovint
# només es coneix al check-in, de manera que les reserves cancel·lades tendeixen
# a quedar amb el país per defecte. Comprovació:
y %>% mutate(local = ifelse(country == "PRT", "PRT", "Internacional")) %>%
  group_by(local, ota = market_segment == "Online TA") %>%
  summarise(taxa = round(mean(canc), 2), n = n(), .groups = "drop")
# -> les reserves internacionals que NO són d'agència en línia es cancel·len
#    només un 4%: massa baix per ser creïble; la comparació per països queda
#    descartada com a troballa.

# ------------------------------------------------------------------------------
# 7.5 P3 (ampliació): arribades no és el mateix que ocupació
# ------------------------------------------------------------------------------
# A l'hotel de vacances les arribades són gairebé iguals tot l'any (x1,4), cosa
# que sorprèn. Hipòtesi: a l'estiu la gent s'hi queda més nits. Per comprovar-ho,
# es reparteix cada estada entre les nits que dura i es compten les habitacions
# ocupades cada nit. S'exclou juliol de 2015 (falten les estades començades al
# juny) i les nits posteriors al 31/08/2017.
nits <- ok %>% select(hotel, dia, durada) %>%
  uncount(durada, .id = "k") %>% mutate(nit = dia + k - 1)
ocupacio <- nits %>% count(hotel, nit) %>%
  filter(nit >= as.Date("2015-08-01"), nit <= as.Date("2017-08-31")) %>%
  mutate(any = year(nit), mes = month(nit)) %>%
  group_by(hotel, any, mes) %>% summarise(hab = mean(n), .groups = "drop") %>%
  group_by(hotel, mes) %>% summarise(ocupades = round(mean(hab)), .groups = "drop")
ocupacio %>% pivot_wider(names_from = hotel, values_from = ocupades)

g <- ggplot(ocupacio, aes(x = factor(mes), y = ocupades, fill = hotel)) +
  geom_col(position = "dodge") + theme_minimal() + scale_fill_manual(values = pal_hotel) +
  geom_hline(yintercept = 180, linetype = "dashed", colour = "#d93a22") +
  labs(title = "Habitacions ocupades per nit (mitjana per mes)",
       subtitle = "L'hotel de vacances s'estanca en unes 180 de juny a setembre: probablement és ple",
       x = "Mes", y = "Habitacions ocupades", fill = "Hotel")
desa(g, "02b_ocupacio_per_nit")
# -> hotel de vacances: de 83 (gener) a 180 (agost), x2,2, amb una meseta a
#    ~176-180 de juny a setembre. Amb l'hotel ple i estades més llargues, no
#    hi caben més arribades: l'estiu es nota en ocupació i preu, no en arribades.
#    No sabem la capacitat real de l'hotel: és una deducció.

# ==============================================================================
# 8. TAULA DE TROBALLES
# ==============================================================================
# | Possible troballa | Evidència que la sustenta | Limitacions o interpretacions alternatives | Decisió i justificació |
# |---|---|---|---|
# | T1. A l'agència en línia, la cancel·lació creix fortament amb l'antelació (urbà 11,6% -> 51,9%; vacances 6,0% -> 56,7%, de 0-7 a >180 dies); en turoperadors i reserva directa no passa del 26%. | Taxes per tram d'antelació, segment i hotel (7.2); es repeteix el 2015, 2016 i 2017; es manté amb preu relatiu; interacció significativa en un model logístic. | Correlació, no causalitat: qui reserva d'hora en línia pot fer-ho perquè la cancel·lació és gratuïta (no tenim la política de cada reserva). Només dos hotels. | ESCOLLIDA com a troballa principal: és robusta, respon directament a P1 i és accionable (overbooking i condicions per canal). |
# | T2. El pes de l'agència en línia creix any rere any (gen-jun: urbà 47% -> 56%, vacances 37% -> 46%; jul-ago vacances 50% -> 59% -> 64%). | Composició per segment en períodes equivalents (7.3). | Només 26 mesos; l'estiu 2015 de l'hotel urbà està distorsionat per grups. Pot reflectir una tendència del sector, no de l'hotel. | Es fa servir com a COMPLEMENT de T1 (explica per què T1 importa ara). Contradiu la hipòtesi de P2. |
# | T3. A l'hotel de vacances les arribades gairebé no canvien (x1,4), però les habitacions ocupades es dupliquen (x2,2) perquè a l'estiu les estades són més llargues (5,3 nits), i s'estanquen en ~180 de juny a setembre (hotel probablement ple); el preu es multiplica per 3,7. | Mitjanes mensuals per any i hotel (7.4) i ocupació per nit (7.5). | No sabem la capacitat real: que l'hotel sigui ple és una deducció. | Es fa servir com a CONTEXT. Matisa la hipòtesi de P3. |
# | Descartada: les reserves "Non Refund" es cancel·len un 99,4%. | 7.1. | Gairebé segur que és un artefacte de registre de blocs de grups/turoperadors. | Descartada com a història; tractada com a problema de qualitat i exclosa. |
# | Descartada: els residents a Portugal cancel·len més (58% vs 24%). | Gràfic local vs internacional (secció 4) i 7.4. | Biaix de registre de la nacionalitat i efecte dels blocs Non Refund. | Descartada: no es pot sostenir amb aquestes dades. |
# ==============================================================================

# ==============================================================================
# 9. DADES PER A LA VISUALITZACIÓ FINAL
# ==============================================================================
# 9.1 Pictograma: reserves que arriben per cada 10 (els dos hotels junts)
y %>% filter(market_segment %in% c("Online TA", "Offline TA/TO", "Direct"),
             lt5 %in% c("0-7", ">180")) %>%
  group_by(market_segment, lt5) %>%
  summarise(n = n(), arriben_de_10 = round(10 * (1 - mean(canc)), 1), .groups = "drop")

picto <- y %>%
  mutate(grup = case_when(
    market_segment == "Online TA"     & lt5 == "0-7"  ~ "Agència en línia, 0-7 dies",
    market_segment == "Offline TA/TO" & lt5 == ">180" ~ "Turoperador, >180 dies",
    market_segment == "Direct"        & lt5 == ">180" ~ "Directa, >180 dies",
    market_segment == "Online TA"     & lt5 == ">180" ~ "Agència en línia, >180 dies")) %>%
  filter(!is.na(grup)) %>% group_by(grup) %>%
  summarise(arriben = 10 * (1 - mean(canc)), .groups = "drop") %>%
  mutate(grup = fct_reorder(grup, arriben))
quadres <- picto %>% crossing(i = 1:10) %>%
  mutate(estat = case_when(i <= floor(arriben) ~ "Arriba",
                           i == floor(arriben) + 1 & arriben %% 1 >= 0.5 ~ "Arriba",
                           TRUE ~ "Es cancel·la"))
g <- ggplot(quadres, aes(x = i, y = grup, fill = estat)) +
  geom_tile(colour = "white", linewidth = 1.5, width = 0.9, height = 0.8) +
  geom_text(data = picto, aes(x = 11.3, y = grup, label = format(round(arriben, 1), decimal.mark = ",")),
            inherit.aes = FALSE, fontface = "bold", size = 5) +
  scale_fill_manual(values = c("Arriba" = "#10203a", "Es cancel·la" = "#d5dde9")) +
  scale_x_continuous(breaks = NULL, limits = c(0.5, 11.8)) + coord_equal() +
  theme_minimal() + theme(panel.grid = element_blank()) +
  labs(title = "De cada 10 reserves, quantes acaben arribant?",
       subtitle = "Els dos hotels junts, sense Non Refund", x = NULL, y = NULL, fill = NULL)
desa(g, "06_pictograma")

# 9.2 Exportació a JSON: la pàgina web llegeix aquestes taules, de manera que
# cada xifra de la visualització surt d'aquest notebook.
library("jsonlite")
y$lt5 <- cut(y$lead_time, c(-1, 7, 30, 90, 180, 1000),
             labels = c("0-7", "8-30", "31-90", "91-180", ">180"))
dades_web <- list(
  hot   = x %>% group_by(hotel) %>% summarise(n = n(), c = round(100 * mean(canc), 1),
                                              c_nr = round(100 * mean(canc[deposit_type != "Non Refund"]), 1)),
  mo    = mensual %>% transmute(hotel, mes, adr = round(adr, 1), dur = round(durada, 2), arr = round(arribades)) %>%
            left_join(ocupacio %>% rename(occ = ocupades), by = c("hotel", "mes")),
  dep   = x %>% group_by(dep = deposit_type) %>% summarise(n = n(), c = round(100 * mean(canc), 1)),
  lt    = y %>% filter(market_segment %in% seg5) %>% group_by(hotel, seg = market_segment, lt = lt5) %>%
            summarise(n = n(), c = round(100 * mean(canc), 1), .groups = "drop"),
  ota   = ota %>% transmute(hotel, per = periode, p = round(100 * pct_ota))
)
write_json(dades_web, "dades_visualitzacio.json", dataframe = "rows", pretty = TRUE)

