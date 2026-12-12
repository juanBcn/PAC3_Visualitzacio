# Reservar d'hora, cancel·lar més

PAC 3 de l'assignatura **Visualització de dades** (Màster en Ciència de Dades, UOC).
Analítica visual i *data storytelling* sobre les reserves de dos hotels de Portugal.

**Visualització:** https://juanbcn.github.io/PAC3_Visualitzacio/

## Idea principal

A les agències de viatges en línia, la probabilitat de cancel·lació es multiplica per més de quatre entre qui reserva l'última setmana i qui ho fa amb més de sis mesos d'antelació. En els turoperadors i la reserva directa amb prou feines canvia. Com que aquest canal ja concentra el 56% de les reserves del 2017, l'overbooking i les condicions de cancel·lació s'haurien de definir per canal i per antelació.

## Contingut

| Fitxer o carpeta | Què és |
| --- | --- |
| `hotel_bookings_PAC3.R` | Notebook en R: neteja, exploració, contrast de les preguntes inicials (secció 7), taula de troballes (secció 8) i exportació de dades per a la web (secció 9) |
| `hotel_bookings.csv` | Conjunt de dades original (119.390 reserves) |
| `grafics/` | Gràfics generats amb ggplot2 en executar el notebook |
| `dades_visualitzacio.json` | Dades exportades des d'R que fa servir la pàgina web |
| `docs/index.html` | Visualització interactiva (publicada amb GitHub Pages) |

## Com reproduir-ho

1. Obrir `hotel_bookings_PAC3.R` amb RStudio, amb el CSV a la mateixa carpeta.
2. Instal·lar els paquets:
   ```r
   install.packages(c("ggplot2", "ggstatsplot", "marimekko", "fitdistrplus", "MASS", "survival", "tidyverse", "lubridate", "countrycode", "scales", "jsonlite"))
   ```
3. *Session → Set Working Directory → To Source File Location* i executar tot el script.
   Es generen la carpeta `grafics/` i el fitxer `dades_visualitzacio.json`.

Els gràfics de la pàgina web es tornen a dibuixar en SVG a partir d'aquest JSON per afegir-hi interactivitat; cada gràfic indica al peu la seva versió en R.

## Font de les dades

N. Antonio, A. de Almeida i L. Nunes (2019). «Hotel booking demand datasets». *Data in Brief*, 22, 41–49. https://doi.org/10.1016/j.dib.2018.11.126

## Ús de la IA

S'ha utilitzat una eina d'IA generativa com a assistent tècnic, principalment per generar codi R i el codi de la pàgina web. El detall és a la memòria de la PAC.
