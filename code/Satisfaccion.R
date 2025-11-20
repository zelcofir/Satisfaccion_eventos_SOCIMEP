# Análisis de la satisfacción de eventos SOCIMEP
# Autor: Frank Zela-Coila
# Fecha: 20/11/2025

# Instalación de paquetes
install.packages("likert")

# Abrir paquetes
library(dplyr)
library(plyr)
library(tidyverse)
library(likert)
library(ggplot2)
library(RColorBrewer)

# Abrir base de datos
df <- readxl::read_xlsx("data/BD_Encuesta de satisfaccion_eventos2024.xlsx",
                        sheet = "BD_chr")

# Filtrar por los que aceptan participar del estudio
df_si <- df %>% 
  filter(acceptance == "Sí")

# Identificarlo como data frame
df_si <- as.data.frame(df_si) 

# Se convierten las variables en  factor
niveles <- c("Totalmente en desacuerdo",
             "En desacuerdo",
             "Neutral",
             "De acuerdo",
             "Totalmente de acuerdo")

df_si$org_evento <- factor(df_si$org_evento, levels = niveles, ordered = TRUE)
df_si$ubi_adecuada <- factor(df_si$ubi_adecuada, levels = niveles, ordered = TRUE)
df_si$personal_apoyo_amable <- factor(df_si$personal_apoyo_amable, levels = niveles, ordered = TRUE)
df_si$tiempo_programado <- factor(df_si$tiempo_programado, levels = niveles, ordered = TRUE)
df_si$recursos_tecno_optimos <- factor(df_si$recursos_tecno_optimos, levels = niveles, ordered = TRUE)
df_si$inscripcion_servicios <- factor(df_si$inscripcion_servicios, levels = niveles, ordered = TRUE)
df_si$informacion_actividades <- factor(df_si$informacion_actividades, levels = niveles, ordered = TRUE)
df_si$info_clara <- factor(df_si$info_clara, levels = niveles, ordered = TRUE)
df_si$calidad_ponencias <- factor(df_si$calidad_ponencias, levels = niveles, ordered = TRUE)
df_si$talleres_paralelos <- factor(df_si$talleres_paralelos, levels = niveles, ordered = TRUE)
df_si$temas_relevantes <- factor(df_si$temas_relevantes, levels = niveles, ordered = TRUE)
df_si$interactuar <- factor(df_si$interactuar, levels = niveles, ordered = TRUE)
df_si$recomendaria <- factor(df_si$recomendaria, levels = niveles, ordered = TRUE)
df_si$expectativas <- factor(df_si$expectativas, levels = niveles, ordered = TRUE)
df_si$expectativas_lleno <- factor(df_si$expectativas_lleno, levels = niveles, ordered = TRUE)
df_si$d_logistica <- factor(df_si$d_logistica, levels = niveles, ordered = TRUE)
df_si$d_edu <- factor(df_si$d_edu, levels = niveles, ordered = TRUE)
df_si$d_networking <- factor(df_si$d_networking, levels = niveles, ordered = TRUE)
df_si$d_valor <- factor(df_si$d_valor, levels = niveles, ordered = TRUE)

# Se coloca nombre a cada variable
df_si <- df_si %>%
  dplyr::rename(
    "Organización (L)" = org_evento, 
    "Ubicación adecuada (L)" = ubi_adecuada, 
    "Personal amable (L)" = personal_apoyo_amable,
    "Tiempo programado (L)" = tiempo_programado,
    "Recursos tecnológicos (L)" = recursos_tecno_optimos,
    "Inscripción/Servicios (L)" = inscripcion_servicios,
    "Información sobre las actividades (L)" = informacion_actividades,
    "Información clara (L)" = info_clara,
    "Calidad de ponencias (E)" = calidad_ponencias,
    "Talleres útiles (E)" = talleres_paralelos,
    "Temas relevantes (E)" = temas_relevantes,
    "Interacción y contactos (N)" = interactuar,
    "Recomendaría (V)" = recomendaria,
    "Cumplió expectativas de aprendizaje (V)" = expectativas,
    "Llenó expectativas (V)" = expectativas_lleno,
    "Logística" = d_logistica, 
    "Educación y aprendizaje" = d_edu, 
    "Networking" = d_networking,
    "Valor - Satisfacción" = d_valor
  ) %>% 
  glimpse()

# Se declara como data frame
df_si <- as.data.frame(df_si) 

# Generación de plots por cada item
plot(likert(df_si[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

# Generación de plots por dominio
plot(likert(df_si[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend


## POR EVENTO
### AGO ----
df_ago <- df_si %>% 
  filter(evento_cat == "AGO") %>% 
  glimpse()

plot(likert(df_ago[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_ago[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend


### CCN ----
df_ccn <- df_si %>% 
  filter(evento_cat == "CCN") %>% 
  glimpse()

plot(likert(df_ccn[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_ccn[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

### JCR ----
df_jcr <- df_si %>% 
  filter(evento_cat == "JCR") %>% 
  glimpse()

plot(likert(df_jcr[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_jcr[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend


## INDIVIDUAL
### I AGO ----
df_iago <- df_si %>% 
  filter(evento == "IAGO") %>% 
  glimpse()

plot(likert(df_iago[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_iago[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend



### II AGO ----
df_iiago <- df_si %>% 
  filter(evento == "IIAGO") %>% 
  glimpse()

plot(likert(df_iiago[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_iiago[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend



### III AGO ----
df_iiiago <- df_si %>% 
  filter(evento == "IIAGO") %>% 
  glimpse()

plot(likert(df_iiiago[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_iiiago[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend



### JCRN ----
df_jcrn<- df_si %>% 
  filter(evento == "JCRN") %>% 
  glimpse()

plot(likert(df_jcrn[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_jcrn[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend


### JCRC ----
df_jcrc<- df_si %>% 
  filter(evento == "JCRC") %>% 
  glimpse()

plot(likert(df_jcrc[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_jcrc[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

### JCRS ----
df_jcrs<- df_si %>% 
  filter(evento == "JCRS") %>% 
  glimpse()

plot(likert(df_jcrs[,c(7:21)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend

plot(likert(df_jcrs[,c(22:25)]), legend.position="right") +
  scale_fill_manual(values = brewer.pal(n=5,"RdYlBu"), 
                    breaks = c("Totalmente en desacuerdo",
                               "En desacuerdo",
                               "Neutral",
                               "De acuerdo",
                               "Totalmente de acuerdo")) + #order and color the likert boxes
  guides(fill = guide_legend(title="Respuestas", reverse = T)) #to reverse the order in the legend


## OTROS
df <- readxl::read_xlsx("data/BD_Encuesta de satisfaccion_eventos2024.xlsx",
                        sheet = "BD_num")

df_si <- df %>% 
  filter(acceptance == "Sí")

df_si <- as.data.frame(df_si) 


df_si$org_evento <- as.integer(df_si$org_evento)
df_si$ubi_adecuada <- as.integer(df_si$ubi_adecuada)
df_si$calidad_ponencias <- as.integer(df_si$calidad_ponencias)
df_si$talleres_paralelos <- as.integer(df_si$talleres_paralelos)
df_si$personal_apoyo_amable <- as.integer(df_si$personal_apoyo_amable)
df_si$tiempo_programado <- as.integer(df_si$tiempo_programado)
df_si$info_clara <- as.integer(df_si$info_clara)
df_si$interactuar <- as.integer(df_si$interactuar)
df_si$temas_relevantes <- as.integer(df_si$temas_relevantes)
df_si$recursos_tecno_optimos <- as.integer(df_si$recursos_tecno_optimos)
df_si$recomendaria <- as.integer(df_si$recomendaria)
df_si$inscripcion_servicios <- as.integer(df_si$inscripcion_servicios)
df_si$informacion_actividades <- as.integer(df_si$informacion_actividades)
df_si$expectativas <- as.integer(df_si$expectativas)
df_si$expectativas_lleno <- as.integer(df_si$expectativas_lleno)
df_si$d_logistica <- as.integer(df_si$d_logistica)
df_si$d_edu <- as.integer(df_si$d_edu)
df_si$d_networking <- as.integer(df_si$d_networking)
df_si$d_valor <- as.integer(df_si$d_valor)


df_si$org_evento <- factor(df_si$org_evento, levels = 1:5, ordered = TRUE)
df_si$ubi_adecuada <- factor(df_si$ubi_adecuada, levels = 1:5, ordered = TRUE)
df_si$calidad_ponencias <- factor(df_si$calidad_ponencias, levels = 1:5, ordered = TRUE)
df_si$talleres_paralelos <- factor(df_si$talleres_paralelos, levels = 1:5, ordered = TRUE)
df_si$personal_apoyo_amable <- factor(df_si$personal_apoyo_amable, levels = 1:5, ordered = TRUE)
df_si$tiempo_programado <- factor(df_si$tiempo_programado, levels = 1:5, ordered = TRUE)
df_si$info_clara <- factor(df_si$info_clara, levels = 1:5, ordered = TRUE)
df_si$interactuar <- factor(df_si$interactuar, levels = 1:5, ordered = TRUE)
df_si$temas_relevantes <- factor(df_si$temas_relevantes, levels = 1:5, ordered = TRUE)
df_si$recursos_tecno_optimos <- factor(df_si$recursos_tecno_optimos, levels = 1:5, ordered = TRUE)
df_si$recomendaria <- factor(df_si$recomendaria, levels = 1:5, ordered = TRUE)
df_si$inscripcion_servicios <- factor(df_si$inscripcion_servicios, levels = 1:5, ordered = TRUE)
df_si$informacion_actividades <- factor(df_si$informacion_actividades, levels = 1:5, ordered = TRUE)
df_si$expectativas <- factor(df_si$expectativas, levels = 1:5, ordered = TRUE)
df_si$expectativas_lleno <- factor(df_si$expectativas_lleno, levels = 1:5, ordered = TRUE)
df_si$d_logistica <- factor(df_si$d_logistica, levels = 1:5, ordered = TRUE)
df_si$d_edu <- factor(df_si$d_edu, levels = 1:5, ordered = TRUE)
df_si$d_networking <- factor(df_si$d_networking, levels = 1:5, ordered = TRUE)
df_si$d_valor <- factor(df_si$d_valor, levels = 1:5, ordered = TRUE)

