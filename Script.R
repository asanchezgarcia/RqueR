
####################################
## R que R
## Álvaro Sánchez-Garcia
## asanchezgarcia@usal.es
#####################################

rm(list = ls()) # Limpiamos nuestro enviroment

# ---- Limpieza de bases de datos ----

# Como siempre, cargamos primero los paquetes que necesitamos!
# install.packages("pacman")
library(pacman) 
p_load(haven, car, tidyverse, dplyr, ggplot2, writexl, readxl, sf, ggspatial, ggrepel, scales) # Aquí ponemos todos los paquetes que vayamos a utilizar

# Abrimos la base de datos
dt <- read_dta("materials/survey/POPPOLw2_ESP_2020.dta")

# Exploramos los nombres de las columnas
names(dt)

# Exploramos la distrubución de nuestras variables
summary(dt)

# Exploramos los atributos de nuestras variables (las preguntas de la encuesta)
attributes(dt$A7)

# Vemos la distribución de una variable categórica
table(dt$A7)

# El porcentaje de casos
prop.table(table(dt$A7))*100

# Vemos los valore de las 10 primeras observaciones 
head(dt$A2, 10)

## 1. Limpiamos la variable edad

dt$age <- dt$A2
dt$age[dt$age == 99 ] <- NA

# Ahora creamos categorías a partir de esos valores
dt$age_re <- dt$age

dt$age_re[dt$age <= 35 ] <- 1
dt$age_re[dt$age > 35 & dt$age <= 65] <- 2
dt$age_re[dt$age > 65 ] <- 3

table(dt$age_re)

# Y, por último le damos los labels
dt$age_re <- factor(dt$age_re,
                    levels = c(1, 2, 3),
                    labels = c("youths", "adults", "elderly"))
table(dt$age_re)

## 2. Limpiamos la variable género
dt$gender <- dt$A4
dt$gender <- factor(dt$gender,
                    levels = c(1,2),
                    labels = c("man", "woman"))
table(dt$gender)

## 3. Limpiamos la variable ingresos
dt$income <- dt$A5
dt$income[dt$income == 98] <- NA
dt$income <- car::recode(dt$income, "c(1,2,3,4,5)=1; c(6,7,8,9,10,11)=2")
dt$income <- factor(dt$income,
                         levels = c(1,2),
                         labels = c("low-income", "high-income"))
table(dt$income)

## 4. Limpiamos la variable de voto
dt$vote <- dt$D4
dt$vote[dt$vote == 98] <- NA

dt$vote <- car::recode(dt$vote, "c(2,14) = 2; c(4,6,9,13) = 4; c(7,8,10,11,12,14,15,16,17,18,20) = 6; c(19,21,22,23,96) = 7")
dt$vote <- factor(dt$vote,
                  levels = c(1,2,3,4,5,6,7),
                  labels = c("PSOE", "PP", "Cs", "UP", "VOX", "NSWPs", "Others"))
table(dt$vote)

# Ahora creamos una dummy para cada partido (nos será muy útil en las regresiones logísticas)
dt <- dt %>%
  mutate(vote_psoe = ifelse(vote == "PSOE", 1, 0),
         vote_pp = ifelse(vote == "PP", 1, 0),
         vote_cs = ifelse(vote == "Cs", 1, 0),
         vote_up =  ifelse(vote == "UP", 1, 0),
         vote_vox = ifelse(vote == "VOX", 1, 0),
         vote_nswp = ifelse(vote == "NSWPs", 1, 0),
         vote_others = ifelse(vote == "Others", 1, 0) )

# Vemos por ejemplo la distribución del PSOE
table(dt$vote_psoe)

## 5. Limpiamos hábitat en una dummy
dt$hab <- dt$A11
dt$hab <- car::recode(dt$hab, "c(1,2)=1; c(3,4,5)=2")
dt$hab <- factor(dt$hab,
                       levels = c(1,2),
                       labels = c("rural", "urban"))

## 6. Limpiamos educación
dt$edu <- dt$A3
dt$edu[dt$edu == 99] <- NA

dt$edu <- car::recode(dt$edu, "c(1,2,3,4) = 1; c(5,6,7,8) = 2")
dt$edu <- factor(dt$edu,
                       levels = c(1,2),
                       labels = c("lower", "upper"))

## 7. Limpiamos interés en la política
dt$int_politics <- dt$B3
dt$int_politics <- car::recode(dt$int_politics, "c(1,2)= 1 ; c(3,4)= 2")
dt$int_politics <- factor(dt$int_politics,
                               levels = c(1,2),
                               labels = c("interested", "non-interesed"))

## 8. Limpiamos ideología
dt$ide <- dt$E1
dt$ide[dt$ide == 98] <- NA

## 9. Limpiamos y reconvertimos confianza en los partidos en desconfianza en los partidos políticos
dt$pp_distrust <- 11 - dt$B10_3
dt$pp_distrust[dt$pp_distrust > 10 ] <- NA

## 10. Creamos una dmmuy entre partidos mainstream y challenger
dt$mainstream <- ifelse(dt$vote %in% c("PP", "PSOE"), "yes", "no")

# ---- Selección y guardado de la base de datos ----

# Seleccionamos las variables que hemos limpiado
dt <- dt %>%
  select(age, age_re, gender, income, vote, vote_psoe, vote_pp, vote_cs, vote_up, vote_vox, vote_nswp, vote_others, hab, edu, ide, pp_distrust)

# Comprobamos que están todas
names(dt)

# Guardamos la base de datos limpia (lo podemos hacer en diferentes formatos)
save(dt, file = "materials/survey/outcome/survey.RData") # En formato .RData
saveRDS(dt, file = "materials/survey/outcome/survey.rds") # En formasto .rds

#install.packages("writexl")
library(writexl)

write_dta(dt, "materials/survey/outcome/survey.dta", version = 14) # En formato .dta (STATA)
write_sav(dt, "materials/survey/outcome/survey.sav") # En formato .sav (SPSS)
write_xlsx(dt, "materials/survey/outcome/survey.xlsx") # En formato .xlsx (Excel)

# ---- Visualización ----

# Abrimos el nuevo data frame (resultados electorales por municipio en elecciones generales entre 2011 y 2023 en Extremadura y Castilla y León)
df <- read_excel("materials/elections.xlsx", sheet = "Sheet 1")

# Comrobamos los nombres de las columnas de este nuevo data frame
names(df)

# Comprobamos la distribución de la misma 
summary(df)

# Vamos con los gráficos, directamente os dejo el código de los gráficos mejorados

## 1. Histograma

df %>%
  filter(year == "2023" ) %>%
  ggplot(aes(pp) ) +
  geom_histogram(binwidth = 1, fill = "#2b8cbe") + # podemos cambiarlo para definir el número de celdas por su amplitud (bind)
  labs(x = "% voto PP", y = "Frecuencia",
       title = "Distribución de voto al PP") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, colour = "grey50", face = "bold") )

## 2. Density plot

df %>%
  filter(year == "2023" ) %>%
  ggplot(aes(psoe) ) +
  geom_density(fill = "#d7301f") +
  labs(x = "% voto PSOE", y = "Densidad",
       title = "Density plot del voto al PSOE (2023)") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, colour = "grey20", face = "bold"),
        axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
        axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"))

## Fusión histogram + density plot

df %>%
  filter(year == "2023" ) %>%
  ggplot(aes(pp) ) +
  geom_histogram(aes(y = ..density..),
                 binwidth = 1,
                 fill = "#2b8cbe") +
  geom_density(colour = "red", linetype = 2) +
  labs(x = "% voto PP", y = "Densidad",
       title = "Density plot del voto al PP (2023)") +
  theme_minimal() +
  theme(plot.title = element_text(size = 14, colour = "grey20", face = "bold"),
        axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
        axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"))

## 3. Violin plot

df %>%
  filter(name_ccaa == "Extremadura" ) %>%
  ggplot(aes(x = podemos, y = year)) +
  geom_violin(fill = "#8c6bb1") +
  coord_flip() +
  labs(title = "Voto a Podemos (2011- 2023)",
       subtitle = "En Extremadura",
       y = "Año",
       x = "Porcentaje") +
  theme_minimal() +
  theme(
    # Título y subtítulo
    plot.title = element_text(size = 14, colour = "grey20", face = "bold"),
    plot.subtitle = element_text(size = 12, colour = "grey40", face = "bold"),

    # Ejes
    axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
    axis.title.y = element_text(size = 9, face = "italic", colour = "grey70") )

## 4. Boxplot (simple)

df %>%
  filter(year == "2023" ) %>%
  ggplot(aes(x = vox)) +
  geom_boxplot(fill = "#41ae76") +
  coord_flip() +
  labs(title = "Voto a Vox",
       subtitle = "En las elecciones generales de 2023",
       x = "Voto a VOX") +
  theme_minimal() +
  theme(
    # Título y subtítulo
    plot.title = element_text(size = 14, colour = "grey20", face = "bold"),
    plot.subtitle = element_text(size = 12, colour = "grey40", face = "bold"),

    # Ejes
    axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"),

    # Quitamos el texto del eje x para que no moleste
    axis.text.x = element_blank())

# Para trabajar con ggplot2 correctamente, debemos transponer nuestra base de datos de formato wider a longer. Allá vamos!
long <- df %>%
  select(- turnout, -pop) %>%
  pivot_longer(cols = 10:14, values_to = "porcentaje", names_to = "partido") # "cols = 10:14" son las columnas que queremos transponer

head(long, 6)

## 5. Boxplot (múltiple)

long$partido <- toupper(long$partido)

colores <- c("#d7301f", "#2b8cbe", "#fe9929", "#8c6bb1", "#41ae76")
names(colores) <- c("PSOE", "PP", "CS", "PODEMOS", "VOX")

long %>%
  ggplot(aes(x = partido, y = porcentaje, fill = partido) ) +
  geom_boxplot() +
  facet_wrap(~year, ncol = 3 ) +
  labs(x = "Partido", y = "% voto",
       title = "Porcentaje de voto a los cinco grandes partidos",
       subtitle = "Desagregado por año") +
  scale_fill_manual(values = colores) +
  theme_minimal() +
  theme(
        # Título y subtítulo
        plot.title = element_text(size = 14, colour = "grey20", face = "bold"),
        plot.subtitle = element_text(size = 12, colour = "grey40", face = "bold"),

        # Título de los ejes
        axis.title.x = element_text(size = 11, face = "bold.italic",  colour = "grey70"),
        axis.title.y = element_text(size = 11, face = "italic", colour = "grey70"),

        # Otros textos
        axis.text.x = element_text(size = 10, angle = 45, hjust = .8),
        strip.text = element_text(size = 12, face = "bold"),

        # Leyenda
        legend.position = "none")

## 6. Gráfico de barras

tab <- long %>%
  filter(year == "2019" ) %>% # Nos quedamos solo con las elecciones del 2019
  group_by(partido) %>% # Agrupamos por partido para sacar la media del voto de cada uno
  summarise(mean = mean(porcentaje, na.rm = T) ) # Muy importante poner "na.rm = T" para que nos elimine los valores perdidos

tab$partido <- toupper(tab$partido)

tab %>%
  ggplot(aes(x = reorder(partido, -mean), y = mean)) +
  geom_col(aes(fill = partido), colour = NA) +
  labs(x = "Partidos",
       y = "Porcentaje") +
  scale_fill_manual(values = colores) +
  theme_minimal() +
  theme(legend.title = element_blank(),
        axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
        axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"))

## 7. Gráfico de líneas

tab <- long %>%
  group_by(partido, year) %>% # Agrupamos por partido para sacar la media del voto de cada uno en cada año
  summarise(mean = mean(porcentaje, na.rm = T) ) # Muy importante poner "na.rm = T" para que nos elimine los valores perdidos

# Convertimos la variable año en numérica para que se visualice mejor
tab$year <- as.numeric(tab$year) 

tab$partido <- toupper(tab$partido)

tab %>%
  ggplot(aes(x = year, y = mean) ) +
  geom_line(aes(colour = partido),
            size = 1) + # Size marca el grosor de la línea
  geom_point(aes(colour = partido),
             size = 2) + # Size marca el tamaño del punto. Con `shape` podéis cambiar la forma de los puntos.
  labs(x = "Años",
       y = "Porcentaje") +
  scale_colour_manual(values = colores) +
  theme_minimal() +
  theme(
    legend.title = element_blank(),
    axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
    axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"))

# Hacemos ese mismo gráfico añadíendole una anotación con la irrupción de Podemos
tab %>%
  ggplot(aes(x = year, y = mean) ) +
  geom_line(aes(colour = partido),
            size = 1) + # Size marca el grosor de la línea
  geom_point(aes(colour = partido),
             size = 2) + # Size marca el tamaño del punto. Con `shape` podéis cambiar la forma de los puntos.
  labs(x = "Años",
       y = "Porcentaje") +
  geom_vline(xintercept = 2014, linetype = 2, colour = "red") + # Añadimos la línea
  annotate("segment", # Añdimos la flecha
           x = 2016, xend = 2014,
           y = 40, yend = 30,
           arrow = arrow(length = unit(0.25, "cm")),
           colour = "red") +

  annotate("text", # Añadimos el texto
           x = 2016,
           y = 42,
           label = "Irrupción de Podemos",
           colour = "red",
           size = 3) +
  scale_colour_manual(values = colores) +
  theme_minimal() +
  theme(
    legend.title = element_blank(),
    axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
    axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"))

## 8. Scatter plot 

# Primero, transponemos la base de datos de wider a longer (pero solo en año 2019)
long <- df %>%
  filter(year == "2019" ) %>% # Nos quedamos solo con las elecciones de 2019
  select(- turnout) %>% # A diferencia del caso anterior, aquí mantenemos el dato de población (pop)
  pivot_longer(cols = 10:14, values_to = "porcentaje", names_to = "partido")

# Comprobamos que la transposición se ha hecho correctamente
head(long, 6)

# Ponemos el nombre de los partidos en mayúsculas
long$partido <- toupper(long$partido)

# Ploteamos el gráfico
long |>
  filter(year == "2023" | pop >= 1000 ) |>
  ggplot(aes(x = pop, y = porcentaje) ) +
  geom_point(aes(colour = partido)) +
  geom_smooth(method = "lm", se = F, colour = "black", fill = NA) +
  labs(x = "Población",
       y = "Porcentaje") +
  facet_wrap(~partido, ncol = 5) +
  scale_colour_manual(values = colores) +
  scale_y_continuous(limits = c(0, 100) ) +
  scale_x_log10(labels = scales::number_format( ),
                breaks = 50000) +
  theme_minimal() +
    theme(
    legend.title = element_blank(),
    axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
    axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"),
    strip.text = element_text(size = 9, face = "bold"))

## 9. Heat map

# Preparamos la base de datos para la visualización del heat map
heat2 <- long %>%
  group_by(name_prov, partido) %>% # Agrupamos por provincia y partido
  summarise(porc = mean(porcentaje, na.rm = T) ) %>% # Para luego calcular la media el voto de cada partido en cada provincia
  mutate(
    label = round(porc, 0), # Le pedimos a R que nos redonde sin decimales
    name_prov = fct_inorder(sort(unique(name_prov)))[match(name_prov, sort(unique(name_prov)))],
    partido = factor(partido, levels = names(colores))
    ) # Ponemos en orden los valores para luego variar el alpha

# Representamos el gráfico
heat2 %>%
  ggplot(aes(x = partido, y = name_prov)) +
  geom_tile(aes(fill = partido, alpha = porc), colour = "white", linewidth = 0.4) +
  geom_text(aes(label = label), colour = "white", size = 3.2, fontface = "bold") +
  scale_fill_manual(values = colores) +
  scale_alpha(range = c(0.25, 1), guide = "none") +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )

# También podemos hacer este mismo gráfico, usando una única paleta de colores si lo que nos interesa es comparar la hegemonía de los partidos en las provincias
heat2 %>%
  ggplot(aes(x = partido, y = name_prov)) +
  geom_tile(aes(fill = porc), colour = "white", linewidth = 0.4) +
  geom_text(aes(label = label), colour = "white", size = 3.2, fontface = "bold") +
  scale_fill_distiller(palette = "Blues", direction = 1) +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )

## 10. Area plot

# Vamos a representar el area plot de los 16 municipios más grandes Castilla y León y Extremadura. 
# Creamos un vector con un listado del código de municipio (code_mun) de estos 16 municipios más grandes (en 2023)

top16 <- df %>%
  filter(year == 2023) %>%        # Filtramos solo datos de 2023
  arrange(desc(pop)) %>%         # Ordenamos por población
  slice_head(n = 16) %>%         # Nos quedamos con las 16 primeras
  pull(code_mun)                 # Extraemos los códigos de municipio

# Filtramos los municipios que están en ese top16
area1 <- df %>%
  filter(code_mun %in% top16)

# Hacemos un pivot longer a la base de datos
area1 <- area1 %>%
  pivot_longer(cols = 10:14, names_to = "partido", values_to = "porcentaje")
names(area1)

# Covnertimos la variable año en numérica (para que quede mejor en el eje de la X)
area1$year <- as.numeric(area1$year)

# Ponemos el nombre de los partidos en mayúsculas
area1$partido <- toupper(area1$partido)

# Representamos el gráfico
area1 %>%
  ggplot() +
  geom_area(aes(x = year, y = porcentaje, fill = partido)) +
  facet_wrap(~name_mun) +
  labs(title = "Evolución del voto",
       subtitle = "En las 16 ciudades más pobladas de Castilla y León y Extremadura",
       x = "Año",
       y = "Porcentaje") +
  scale_fill_manual(values = colores) +
  theme_minimal() +
  theme(

    # Leyenda
    legend.title = element_blank(),
    legend.position = "bottom",

    # Título y subtítulo
    plot.title = element_text(size = 14, colour = "grey20", face = "bold"),
    plot.subtitle = element_text(size = 12, colour = "grey40", face = "bold"),

    # Ejes
    axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
    axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"),

    # Texto interno (el nombre de los municipios)
    strip.text = element_text(size = 9, face = "bold"))

# Ahora hacemos otro gráfico de área solo con las 4 ciudades más grandes.
top4 <- df %>%
  filter(year == 2023) %>%        # Filtramos solo datos de 2023
  arrange(desc(pop)) %>%         # Ordenamos por población
  slice_head(n = 4) %>%         # Nos quedamos con las 4 primeras
  pull(code_mun)                 # Extraemos los códigos de municipio

# Hacemos el pivot_longer
area2 <- df %>%
  filter(code_mun %in% top4) %>%
  pivot_longer(cols = 10:14, names_to = "partido", values_to = "porcentaje")

area2$partido <- toupper(area2$partido)

# Ponemos el orden de los partidos de izquierda a derecha
area2$partido <- factor(
  area2$partido,
  levels = c("VOX", "PP", "CS", "PSOE", "PODEMOS")
)

area2$year <- as.numeric(area2$year)

area2 %>%
  ggplot() +
  geom_area(aes(x = year, y = porcentaje, fill = partido), position = "fill") + # Con el fill estandarizamos el porcentaje
  facet_wrap(~name_mun) +
  labs(title = "Evolución del voto",
       subtitle = "En las 4 ciudades más pobladas de Castilla y León y Extremadura",
       x = "Año",
       y = "Porcentaje") +
  scale_fill_manual(values = colores) +
  geom_hline(yintercept = 0.5, linetype = 2, colour = "grey40") +
  coord_flip() +
  theme_minimal() +
  theme(

    # Leyenda
    legend.title = element_blank(),
    legend.position = "bottom",

    # Título y subtítulo
    plot.title = element_text(size = 14, colour = "grey20", face = "bold"),
    plot.subtitle = element_text(size = 12, colour = "grey40", face = "bold"),

    # Ejes
    axis.title.x = element_text(size = 9, face = "bold.italic",  colour = "grey70"),
    axis.title.y = element_text(size = 9, face = "italic", colour = "grey70"),

    # Texto interno (el nombre de los municipios)
    strip.text = element_text(size = 9, face = "bold"))

# Para guardar los gráficos, debemos correr este código, INMEDIATAMENTE DESPUÉS del gráfico que queremos guardar

ggsave(filename = "Slides_fig/outcome/area_plot.png", 
       width = 10, # ancho
       height = 10, # alto
       units = "in", # unidades
       dpi = 300, # puntos por pulgada
       bg = "white" # color del fondo
)

## 12. Mapas

# install.packages("sf")
library(sf)

# Abrimos el objeto especial con la función st_read de "sf"
map <- st_read("materials/map.geojson")

# Exploramos los nombres de las columnas de nuestro data frame electoral
names(df)

# Exploramos los nombres de las columnas de nuestro data frame espacial
names(map)

# Unimos ambos data sets utilizando como key variable "code_mun" (código de municipio)
map <- map %>% select(-name_mun)
df_map <- merge(df, map, by = "code_mun")

# Para hacer mapas más chulos recomendo utilizar la librería "ggspatial"
# install.packages("ggspatial")
library(ggspatial)

# Para que el gráfico sea más ligero, vamos a quedarnos solo con Extremadura
df_ext <-  df_map |>
  filter(name_ccaa == "Extremadura")

# En la visualización de mapas suelen ser especialmente útiles la visualizaciones por cuartiles (choropleth map). Calculamos los cuartiles de los 5 grandes partidos
df_ext <- df_ext |>
  filter(year == "2019" ) |> # Nos quedamos con las elecciones de abril del 2019
  mutate(vox_cut = cut_number(vox, n = 4) ) |>
  mutate(podemos_cut = cut_number(podemos, n = 4) ) |>
  mutate(psoe_cut = cut_number(psoe, n = 4) ) |>
  mutate(pp_cut = cut_number(pp, n = 4) ) |>
  mutate(cs_cut = cut_number(cs, n = 4) ) |>
  drop_na(vox_cut, podemos_cut, psoe_cut, pp_cut, cs_cut)

# Representamos el mapa
df_ext |>
  ggplot() +
  geom_sf(aes(fill = vox_cut, geometry = geometry), size = 0.00000000000000000001, colour = "transparent", show.legend = T) +
  coord_sf(label_graticule= "", ndiscr=0) +
  scale_fill_manual(values = c("#E9F7EF", "#A9DFBF", "#52BE80", "#229954"), name = "VOX") +
  annotation_north_arrow(location='tl', height = unit(1.2, "cm"), width = unit(1.2, "cm")) +
  theme_minimal() +
  theme(text = element_text(size = 12),
        legend.position = "right",
        title = element_text(size = 12),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 14, face = "bold"))

# Ahora en cambio, vamos a utilizar Castilla y León para hacer un mapa con los valores continuos en lugar de cuartiles
# Creamos el dataframe de SOLO Castilla y León
df_cyl <-  df_map |>
  filter(name_ccaa == "Castilla y León")

# Representamos el mapa
df_cyl |>
  ggplot() +
  geom_sf(aes(fill = pp, geometry = geometry), size = 0.00000000000000000001, colour = "transparent", show.legend = T) +
  # coord_sf(datum = NA) + # Quitamos esto para que se vean las coordenadas
  scale_fill_gradient(
      low = "white",
      high = "#2b8cbe",
      limits = c(30, 70),
      oob = scales::squish, # Para corregir el problema de los outliers
      name = "PP vote share (%)",
      na.value = "grey90") +
  annotation_north_arrow(location='tl', height = unit(1.2, "cm"), width = unit(1.2, "cm")) +
  theme_minimal() +
  theme(text = element_text(size = 12),
        legend.position = "right",
        title = element_text(size = 12),
        legend.text = element_text(size = 14),
        legend.title = element_text(size = 14, face = "bold"))

# Otro tipo de mapas muy interesantes son los winners maps, en los que se representa que partido ganó en cada municipio
# Primero creamos un nuevo dataset con las elecciones de 2019 y hacemos un pivot_longer
winners <- df |>
  filter(year == "2019" ) |>
  select(-turnout) |>
  pivot_longer(cols = 10:14, values_to = "porcentaje", names_to = "party")

# De ese dataset extreaemos el nombre y el porcentaje de voto del partido ganador
winners <- winners %>%
  group_by(code_mun) %>%
  mutate(orden = min_rank(-porcentaje),
         winner = party[orden==1][1],
         winner_pc = porcentaje[orden==1][1])

# Exploramos la base de datos resultante
head(winners)[, c(8, 11:15)]

# Cargamos dos nuevas librerías 

# install.packages("scales")
# install.packages("ggrepel")

library(scales)
library(ggrepel)

# Unimos el dataset de winners con la geometría especial
winners <- left_join(winners, map, by = "code_mun") |>
  ungroup() |>
  st_as_sf()

# Y ahora, como le queremos meter un poco de magia. Vamos a pintar en el mapa el nombre de los municipios con más de 50.000 hab. Para ello creamos un data set nuevo con los labels de estos municipios.
labels_winners <- winners |>
  filter(pop > 50000) |>
  st_centroid()

# Ponemos el nombre de los partidos en mayúsculas
winners$winner <- toupper(winners$winner)

# Graficamos el mapa
winners |>
  drop_na() |>
  ggplot() +
  geom_sf(aes(fill = winner, alpha = winner_pc, geometry = geometry),
          size = 0.00000000000000000001, colour = "transparent", show.legend = F) + # Legend off
  coord_sf(label_graticule= "", ndiscr=0) +
  geom_sf_text( data = labels_winners,
                aes(label=name_mun), family="Arial", size=3 ) +
  scale_fill_manual(values = colores) +
  theme_minimal() +
  labs(title = "Partido ganador y porcentaje de voto en el Extremadura y Castilla y León",
       subtitle = "Desagregado por municipios",
       caption = "Fuente: Ministerio del Interior",
       x = " ",
       y = " ")

# También podemos hacer mapas interactivos. Primero cargamos las librerías

#install.packages("leaflet")
#install.packages("htmltools")

library(leaflet) 
library(htmltools) 

# Para aligerar, nos vamos a quedar, solo con Castilla y León en las elecciones generales de 2023
map_int <-  df_map |>
  filter(name_ccaa == "Castilla y León" & year == "2023")

# Convertimos el dataframe en un dataframe espacial
map_int <- st_as_sf(map_int) 

map_int <- map_int %>%
  st_transform(4326) %>% # Adaptamos el sistema de coordenadas para leaflet (WGS84)
  mutate(
    pp = as.numeric(pp),
    name_mun = as.character(name_mun),
    pp_squish = pmin(pmax(pp, 30), 70),  # Limitamos para el rango 30-70 como en tu ggplot (squish)
    popup = paste0(
      "<b>", name_mun, "</b><br/>",
      "PP: ", sprintf("%.1f", pp), "%"
    ),
    tip = paste0(name_mun, " — ", sprintf("%.1f", pp), "%")
  )

# Simplificamos la geometría (es decir, que el mapa sea menos "pesado")
map_int <- rmapshaper::ms_simplify(map_int, keep = 0.03, keep_shapes = TRUE) 

# Fijamos los colores de las paletas
pal <- colorNumeric(
  palette = colorRampPalette(c("white", "#2b8cbe"))(256),
  domain = c(30, 70),
  na.color = "grey90"
)

# Pintamos el mapa
leaflet(map_int) %>%
  addProviderTiles(providers$CartoDB.Positron) %>%
  addPolygons(
    fillColor = ~pal(pp_squish),
    fillOpacity = 0.85,
    color = "transparent",
    weight = 0.2,
    popup = ~popup,
    label = ~tip,
    labelOptions = labelOptions(
      direction = "auto",
      opacity = 0.9,
      textsize = "12px"
    )
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal,
    values = ~pp_squish,
    title = "PP vote share (%)"
  )

# Por último, vamos a aprender a hacer gráficos de puntos. Para ello, cargamos un dataset de todas las asociaciones regristradas en Castilla y León

aso <- read_excel("materials/asociaciones.xlsx")

# Exploramos el nombre de sus columnas
names(aso)

# Estas bases de datos suelen venir bastante sucias. Hacemos una primera limpieza quedándonos solo con las variables que nos interesan y eliminando aquellos casos en los que no tenemos la dirección (va a ser muy importante)
aso <- aso %>%
  select(Asociación, Domicilio, Municipio, Provincia, C_Postal) %>% # Estas son las variables que nos pueden llegar a interesar
  filter(
    !is.na(Domicilio),
    !is.na(Municipio),
    Domicilio != "",
    Municipio != ""
  )

# En concreto, vamos a pintar en el mapa la ubicación de unas asociaciones muy concretas (las peñas madridistas!). Cargamos una librería que nos va a ser muy útil para esto:

# install.packages("stringr")
library(stringr)

# En este caso, le estamos diciendo a R que nos deje solo en nuestro dataset las asociaciones en cuyo nombre ("Asociación") contenga "madridista" o "real madrid".
aso <- aso %>%
  filter(str_detect(Asociación, regex("madridista|real madrid", ignore_case = TRUE))) # regex = Regular Expresions

# Comprobamos que el filtro ha funcionado correctamente
head(aso, 6)

# Antes de usar la herramienta que nos va a ayudar a geolocalizar las sedes de las asociaciones. Vamos a ponérselo fácil y construir una variable de direcciones coherente. Para ello, primero, eliminamos abreviaturas e inconsistencias 
aso <- aso %>%
  mutate(
    # Eliminamos texto entre paréntesis
    Domicilio = str_remove_all(Domicilio, "\\(.*?\\)"),

    # Lo mismo con lo que va después de un guión
    Domicilio = str_remove(Domicilio, "-.*$"),

    # Pasamos a mayúsculas
    Domicilio = str_to_upper(Domicilio),
    Municipio = str_to_upper(Municipio),
    Provincia = str_to_upper(Provincia),

    # Limpiamos espacios
    Domicilio = str_squish(Domicilio),
    Municipio = str_squish(Municipio),
    Provincia = str_squish(Provincia),

    # CALLE
    Domicilio = str_replace_all(Domicilio, "\\bC/\\.?\\s*", "CALLE "),
    Domicilio = str_replace_all(Domicilio, "\\bC\\.\\s*", "CALLE "),

    # PLAZA
    Domicilio = str_replace_all(Domicilio, "\\bPZA\\.?\\s*", "PLAZA "),
    Domicilio = str_replace_all(Domicilio, "\\bPL\\.(?=\\s|$)", "PLAZA "),
    Domicilio = str_replace_all(Domicilio, "\\bPL(?=\\s|$)", "PLAZA "),

    # AVENIDA
    Domicilio = str_replace_all(Domicilio, "\\bAVDA\\.?\\s*", "AVENIDA "),

    # CARRETERA
    Domicilio = str_replace_all(Domicilio, "\\bCRTA\\.?\\s*", "CARRETERA "),
    Domicilio = str_replace_all(Domicilio, "\\bCTRA\\.?\\s*", "CARRETERA "),

    # Número abreviado
    Domicilio = str_replace_all(Domicilio, "\\b(Nº|NO\\.?|NUM\\.?|NÚM\\.?)\\s*", " "),

    # Limpiar espacios otra vez
    Domicilio = str_squish(Domicilio)
  )

# Una vez tenemos límpios los diferentes parámetros, creamos una nueva variable "dir_full" compuesta de Dirección + Municipio + Provincia + Código Postal + España
aso <- aso %>%
  mutate(
    dir_full = paste(Domicilio, Municipio, Provincia, C_Postal, "ESPAÑA", sep = ", ")
  )

# Comprobamos estas direcciones
head(aso$dir_full, 3)

# Ahora que tenemos las direcciones más o menos limpias, vamos a geolocalizarlas! Para ello usamos la herramienta "tidygeocoder". 

# install.packages("tidygeocoder")
library(tidygeocoder) 

aso <- aso %>%
  geocode(
    address = dir_full,
    method = "osm", # Open Street Maps
    lat = lat,
    long = lon
  )

# Eliminamos aquellas observaciones para las que no hemos podido extraer las coordenadas. 
aso <- aso %>%
  drop_na(lat, lon)

count(aso)

# Adaptamos el sistema de coordenadas
aso <- st_as_sf(
  aso,
  coords = c("lon", "lat"),
  crs = 4326
)

# Filtramos el dataframe espacial para quedarnos solo con las provincias de Castilla y León
prov_cyl <- c("05", "09", "24", "34", "37", "40", "42", "47", "49") # El código de las 9 provincias de CyL

map_cyl <- map %>%
  mutate(code_mun = as.character(code_mun),
         cod_prov = substr(code_mun, 1, 2)) %>%
  filter(cod_prov %in% prov_cyl)

# Adaptamos la geometría
map_cyl <- st_transform(map_cyl, 4326)

# Ploteamos el mapa
ggplot() +
  geom_sf(data = map_cyl, fill = "grey95", color = "grey60", linewidth = 0.1) +
  geom_sf(data = aso, color = "#d7301f", size = 1, alpha = 0.8) +
  coord_sf(datum = NA) +
  theme_minimal() +
  labs(
    title = "Peñas madridistas",
    subtitle = "En Castilla y León",
    caption = "Fuente: Elaboración propia con datos de la Junta de Castilla y León"
  ) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(face = "italic", size = 11),
    plot.caption = element_text(size = 10)
  )

# También podemos jugar con otros "themes" creados por otros desarrolladores, en este caso, vamos a probar con el The Economist

# install.packages("ggthemes")
library(ggthemes) 

# Lo representamos
ggplot() +
  geom_sf(data = map_cyl, fill = "grey95", color = "grey60", linewidth = 0.1) +
  geom_sf(data = aso, color = "#d7301f", size = 1, alpha = 0.8) +
  coord_sf(datum = NA) +
  theme_economist() +
  labs(
    title = "Peñas madridistas",
    subtitle = "En Castilla y León",
    caption = "Fuente: Elaboración propia con datos de la Junta de Castilla y León"
  )

## 13. Dashboards

# install.packages("plotly")
library(plotly)

# Leemos los datos electorales
df <- read_excel("materials/elections.xlsx", sheet = "Sheet 1")

# Preparar datos en formato largo
tab <- df %>%
  filter(name_ccaa == "Extremadura") %>% # Nos quedamos con Extremadura
  select(name_mun, year, pp, psoe, vox, cs, podemos) %>% # Solo estas variables
  mutate(
    year = as.numeric(year),
    pp = as.numeric(pp),
    psoe = as.numeric(psoe),
    vox = as.numeric(vox),
    cs = as.numeric(cs),
    podemos = as.numeric(podemos)
  ) %>%
  pivot_longer(
    cols = c(pp, psoe, vox, cs, podemos),
    names_to = "partido",
    values_to = "porcentaje"
  ) %>%
  mutate(partido = toupper(partido)) %>%
  filter(!is.na(name_mun), !is.na(year), !is.na(porcentaje)) %>%
  arrange(name_mun, partido, year)

# Colores oficiales
colores <- c(
  "PSOE" = "#d7301f",
  "PP" = "#2b8cbe",
  "CS" = "#fe9929",
  "PODEMOS" = "#8c6bb1",
  "VOX" = "#41ae76"
)

# Municipios y partidos
municipios <- unique(tab$name_mun)
partidos <- c("PSOE", "PP", "CS", "PODEMOS", "VOX")

# Crear gráfico vacío
fig <- plot_ly()

# Añadir una traza por partido dentro de cada municipio
for (m in municipios) {
  for (p in partidos) {

    d <- tab %>%
      filter(name_mun == m, partido == p)

    fig <- fig %>%
      add_trace(
        data = d,
        x = ~year,
        y = ~porcentaje,
        type = "scatter",
        mode = "lines+markers",
        name = p,
        legendgroup = p,
        showlegend = m == municipios[1],  # solo mostrar leyenda una vez
        visible = m == municipios[1],     # solo el primer municipio visible al inicio
        line = list(color = colores[p]),
        marker = list(color = colores[p])
      )
  }
}

# Crear botones del menú desplegable
botones <- lapply(seq_along(municipios), function(i) {

  # vector lógico de visibilidad: una posición por traza
  vis <- rep(FALSE, length(municipios) * length(partidos))

  # activar las 5 trazas del municipio i
  inicio <- (i - 1) * length(partidos) + 1
  fin <- inicio + length(partidos) - 1
  vis[inicio:fin] <- TRUE

  list(
    method = "update",
    args = list(
      list(visible = vis),
      list(title = municipios[i])
    ),
    label = municipios[i]
  )
})

# Dibujar gráfico final
fig %>%
  layout(
    title = list(text = municipios[1]),
    xaxis = list(title = "Años"),
    yaxis = list(title = "Porcentaje"),
    updatemenus = list(
      list(
        type = "dropdown",
        active = 0,
        y = 1.15,
        buttons = botones
      )
    )
  )

# ---- Regresiones ----

## 1. Regresiones lineales

# Corremos el modelo
fit1 <- lm(pp_distrust ~ age + gender + income + hab + ide,
          data = dt)

# Mostramos sus outcomes
summary(fit1)

# Hay diferentes formas de exportar los modelos. Primero, vemos las tablas. 

#install.packages("stargazer")
library(stargazer) 

stargazer(fit1,
          type="text", # También podéis utilizar html
          dep.var.labels=c("Party politics distrust"), # El nombre de la variable dependiente 
          covariate.labels = c("Age", "Woman", "High income", "Urban", "Ideology", "Constant")) # El nombre de las variables independientes

# También se puede exportar como un gráfico. Para ello cargamos la siguiente librería:

# install.packages("jtools")
library(jtools) 

# Representamos los coeficientes
plot_coefs(
  model = fit1,

  # Ponemos doble intervalo de confianza
  ci_level = .95,
  inner_ci_level = .90,

  # Ponemos nombre al modelo
  model.names = "Political Parties distrust",

  # Customizamos los nombre de las variables
  coefs = c(
    "Age" = "age",
    "Woman" = "genderwoman",
    "High-income" = "incomehigh-income",
    "Urban" = "haburban",
    "Ideology" = "ide"),

  # Cambiamos el color
  colors = "grey50"
)

## 2. Regresión logística

fit2 <- glm(vote_pp ~ age + gender + income + hab + ide,
            family = "binomial", # Es lo que determina que nuestro modelo sea logit
            data = dt)

# Mostramos los outcomes
summary(fit2)

# Calculamos los ODD Ratios
exp(cbind(OR = coef(fit2), confint(fit2)))

# Exportamos la tabla
stargazer(fit2,
          type="text",
          dep.var.labels=c("Vote PP"),
          covariate.labels = c("Age", "Woman", "High income", "Urban", "Ideology", "Constant"))

# Representamos el gráfico con los coeficientes
plot_coefs(
  model = fit2,

  # Ponemos doble intervalo de confianza
  ci_level = .95,
  inner_ci_level = .90,

  # Ponemos nombre al modelo
  model.names = "Vote PP",

  # Customizamos los nombre de las variables
  coefs = c(
    "Age" = "age",
    "Woman" = "genderwoman",
    "High-income" = "incomehigh-income",
    "Urban" = "haburban",
    "Ideology" = "ide"),

  # Cambiamos el color
  colors = "grey70"
)
