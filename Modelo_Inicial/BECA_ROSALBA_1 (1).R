#-----------------------------------
  #L I B R E R I A S
#-----------------------------------
require(readr)
require(readxl)
require(dplyr)
library(tidyverse)
require(lubridate)
library(ggplot2)
library(zoo)
library(lubridate)
library(tidytext)
#-----------------------------------------------
  #E X T R A C C I O N D E A R C H I V O S
#-----------------------------------------------
  
diccionario <- read_xlsx("C:/Users/DELL/Desktop/Nueva carpeta/CatMigrIrreg_2023.xlsx")
archivos <- c(
  "C:/Users/DELL/Desktop/Nueva carpeta/BD_PerSitIrreg_2020.csv",
  "C:/Users/DELL/Desktop/Nueva carpeta/BD_PerSitIrreg_2021.csv",
  "C:/Users/DELL/Desktop/Nueva carpeta/BD_PerSitIrreg_2022.csv",
  "C:/Users/DELL/Desktop/Nueva carpeta/BD_PerSitIrreg_2023.csv"
)

data_completa <- map_dfr(archivos, read_csv)

# Verificamos que se hayan cargado todos los datos.
# Revisa cuántas filas (rows) y columnas (columns) tiene.
glimpse(data_completa)

unique(data_completa$A_ENT)

#-----------------------------------------------
# P R E P A R A R  D A T O S 
#----------------------------------------------
data_preparada <- data_completa %>%
  mutate(
    # 1. Crear una columna de fecha real (formato YYYY-MM-DD)
    #    Usamos el día 01 como marcador para el mes.
    fecha_evento = make_date(year = A_ENT, month = M_ENT),
    
    # 2. Convertir la Nacionalidad (NAC) a un factor (categoría)
    #    Esto es crucial para que group_by() funcione bien.
    nacionalidad = as.factor(NAC)
  )

# Revisa las nuevas columnas creadas al final
glimpse(data_preparada)


migrantes_continente <- data_preparada %>%
  group_by(A_ENT,M_ENT,CONT)%>%
  summarise(personas = n()) %>%
  mutate(fecha = paste(A_ENT, sprintf("%02d", M_ENT), sep = "-"))%>%
  mutate(
    # Creamos una nueva columna llamada 'continente'
    continente = case_when(
      CONT == 1 ~ "América del Norte",
      CONT == 2 ~ "América Central",
      CONT == 3 ~ "Islas del Caribe",
      CONT == 4 ~ "América del Sur",
      CONT == 5 ~ "Europa",
      CONT == 6 ~ "Asia",
      CONT == 7 ~ "Oceanía",
      CONT == 8 ~ "África",
      CONT == 9 ~ "Apátridas",
      CONT == 99 ~ "No especificado",
      
      # 'TRUE' actúa como un "else" o "de lo contrario"
      # por si hubiera algún otro número inesperado
      TRUE ~ as.character(CONT) 
    )
  )

migrantes_continente_anual <- data_preparada %>%
  group_by(A_ENT,CONT)%>%
  summarise(personas = n()) %>%
  mutate(
    # Creamos una nueva columna llamada 'continente'
    continente = case_when(
      CONT == 1 ~ "América del Norte",
      CONT == 2 ~ "América Central",
      CONT == 3 ~ "Islas del Caribe",
      CONT == 4 ~ "América del Sur",
      CONT == 5 ~ "Europa",
      CONT == 6 ~ "Asia",
      CONT == 7 ~ "Oceanía",
      CONT == 8 ~ "África",
      CONT == 9 ~ "Apátridas",
      CONT == 99 ~ "No especificado",
      
      # 'TRUE' actúa como un "else" o "de lo contrario"
      # por si hubiera algún otro número inesperado
      TRUE ~ as.character(CONT) 
    )
  )


migrantes_continente <- migrantes_continente %>%
  arrange(fecha) %>% 
  mutate(fecha = factor(fecha, levels = unique(fecha)))

#--------------------------------------------
#SERIE MENSUAL MENORES Y MAS NACIONALIDADES
#--------------------------------------------

migrantes_menores <- data_preparada%>%
  filter(EDAD < 18)%>%
  group_by(nacionalidad)%>%
  summarise(personas = n())%>%
  arrange(desc(personas))


serie_menores <- data_preparada %>%
  filter(NAC %in% c(migrantes_menores$nacionalidad[1:10])) %>%
  filter(EDAD < 18) %>%
  filter(A_ENT > 2019) %>%
  group_by(A_ENT, M_ENT) %>%
  summarise(personas = n(), .groups = 'drop') %>%
  arrange(A_ENT, M_ENT) %>% 
  mutate(
    Fecha_str = paste(A_ENT, sprintf("%02d", M_ENT), sep = "-"),
    Fecha_factor = factor(Fecha_str, levels = unique(Fecha_str))
  )


etiquetas1 <- levels(serie_menores$Fecha_factor)
etiquetas_mostradas1 <- all_labels[seq(1, length(etiquetas1), by = 6)]

ggplot(serie_menores,aes(x = Fecha_factor, y = personas, group = 1)) + 
  geom_line(linewidth = 1, color = "steelblue") + 
  geom_point(size = 2, color = "steelblue") +
  labs(
    title = "Tendencia de Migrantes Menores (Top 10 Nacionalidades)",
    x = "Fecha (Año-Mes)", 
    y = "Número de Personas Menores de 18 anos"
  ) +
  scale_x_discrete(breaks = etiquetas_mostradas1) + 
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )
#--------------------------------------------
#SERIE  M E N S U A L  M A Y O R E S  Y MAS  NACIONALIDADES
#--------------------------------------------  
 
migrantes_mayores <- data_preparada%>%
  filter(EDAD >= 18)%>%
  group_by(nacionalidad)%>%
  summarise(personas = n())%>%
  arrange(desc(personas))

serie_mayores <- data_preparada%>%
  filter(NAC %in% c(migrantes_mayores$nacionalidad[1:10]))%>%
  filter(EDAD>=18)%>%
  filter(A_ENT>2019)%>%
  group_by(A_ENT,M_ENT)%>%
  summarise(personas = n(), .groups = 'drop') %>%
  arrange(A_ENT, M_ENT) %>% 
  mutate(
    Fecha_str = paste(A_ENT, sprintf("%02d", M_ENT), sep = "-"),
    Fecha_factor = factor(Fecha_str, levels = unique(Fecha_str))
  )


etiquetas2 <- levels(serie_mayores$Fecha_factor)
etiquetas_mostradas2 <- all_labels[seq(1, length(etiquetas2), by = 6)]

ggplot(serie_mayores,aes(x = Fecha_factor, y = personas, group = 1)) + 
  geom_line(linewidth = 1, color = "steelblue") + 
  geom_point(size = 2, color = "steelblue") +
  labs(
    title = "Tendencia de Migrantes Mayores (Top 10 Nacionalidades)",
    x = "Fecha (Año-Mes)", 
    y = "Número de Personas Mayores de 18 anos"
  ) +
  scale_x_discrete(breaks = etiquetas_mostradas2) + 
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )


#--------------------------------------------
#E T I Q U E T A S P A R A G R A F I C O S
#--------------------------------------------

etiquetas <- levels(migrantes_continente$fecha)
etiquetas_mostradas <- etiquetas[seq(1, length(etiquetas), by = 3)]


#-------------------------------------

  # Z O N A  D E G R A F I C O S
  
#-------------------------------------  


#------------------------------------
#Serie mensual por continente
#-------------------------------------
ggplot(migrantes_continente_anual, 
       aes(x = A_ENT, y = personas, color = continente, group = continente)) +
  geom_line(linewidth = 1) +  # Dibuja las líneas
  geom_point(size = 2) +      # Añade puntos en cada año
  labs(
    title = "Tendencia de Migrantes por Continente (Mensual)",
    x = "Fecha",
    y = "Número de Personas",
    color = "Continente"
  ) +
  scale_x_discrete() + 
  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 3)
  )


ggplot(migrantes_continente, 
       aes(x = fecha, y = personas)) +
  geom_line(linewidth = 1, color = "blue") + # Una línea simple
  geom_point(size = 2, color = "blue") +
  facet_wrap(~ continente, scales = "free_y") + # <-- La magia: crea un mini-gráfico por Continente
  labs(
    title = "Tendencia Individual por Continente por mes",
    x = "Año",
    y = "Número de Personas"
  ) +
  theme_bw() # Un tema que funciona bien con facetas




ggplot(migrantes_continente, 
       aes(x = fecha, y = personas, group = 1)) +
  geom_line(linewidth = 1, color = "blue") +
  facet_wrap(~ continente, scales = "free_y") +
  scale_x_discrete(
    breaks = etiquetas_mostradas
  ) +
  
  labs(
    title = "Tendencia Individual por Continente por mes",
    x = "Fecha (Año-Mes)", # Etiqueta actualizada
    y = "Número de Personas"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)
  )


ggplot(migrantes_continente, 
       aes(x = fecha, y = personas, fill = continente)) +
  geom_col(position = "stack") + 
  labs(
    title = "Composición de Migrantes por Año",
    x = "Año",
    y = "Número Total de Personas",
    fill = "Continente"
  ) +
  scale_x_discrete(breaks = etiquetas_mostradas) + 
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 3)
  )

#--------------------------------------
#T A R E A S      P E N D I E N T E S
#---------------------------------------

#1.-Series mensuales según tipo de resolución (RES) y SEXO 


RES_Hombres_Mayores<- data_preparada %>%
  filter(SEX == 1)%>%
  filter(G_EDAD > 2)%>%
  filter(A_ENT>2019)%>%
  group_by(A_ENT,M_ENT,RES) %>% 
  summarise(personas = n(), .groups = 'drop')%>%
  mutate(Resolucion = case_when(
      RES == 101 ~ "Retorno Asistido",
      RES == 102 ~ "Deportacion",
      RES == 103 ~ "Retorno asistido de Menores",
      RES == 200 ~ "Oficio de Regularizacion",
      RES == 300 ~ "Oficio de salida definitiva del pais",
      RES == 400 ~ "Solicitud de Refugio",
      RES == 500 ~ "Abandono de PAM ",
      RES == 600 ~ "Otros",
      RES == 700 ~ "En procedimiento",
      TRUE ~ as.character(RES)))%>%
  ungroup()%>%  
  arrange(A_ENT, M_ENT) %>% 
  mutate(
    Fecha_str = paste(A_ENT, sprintf("%02d", M_ENT), sep = "-"),
    Fecha_factor = factor(Fecha_str, levels = unique(Fecha_str))
  )
      # .groups = 'drop' es una buena práctica

etiquetas3 <- levels(RES_Hombres_Mayores$Fecha_factor)
etiquetas_mostradas3 <- etiquetas[seq(1, length(etiquetas3), by = 3)]


ggplot(RES_Hombres_Mayores, 
       aes(x = Fecha_factor, y = personas, color = Resolucion, group = Resolucion)) +
  geom_line(linewidth = 1) +  # Dibuja las líneas
  geom_point(size = 2) +      # Añade puntos en cada año
  labs(
    title = "Tendencia Mensual de Migrantes Mayores de edad por Resolucion ",
    x = "Fecha",
    y = "Número de Personas",
    color = "Tipo de Resolucion"
  ) +
  scale_x_discrete(breaks=etiquetas_mostradas3) + 
  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 3)
  )


RES_Mujeres_Mayores<- data_preparada %>%
  filter(SEX == 2)%>%
  filter(G_EDAD > 2)%>%
  filter(A_ENT>2019)%>%
  group_by(A_ENT,M_ENT,RES) %>% 
  summarise(personas = n(), .groups = 'drop')%>%
  mutate(Resolucion = case_when(
    RES == 101 ~ "Retorno Asistido",
    RES == 102 ~ "Deportacion",
    RES == 103 ~ "Retorno asistido de Menores",
    RES == 200 ~ "Oficio de Regularizacion",
    RES == 300 ~ "Oficio de salida definitiva del pais",
    RES == 400 ~ "Solicitud de Refugio",
    RES == 500 ~ "Abandono de PAM ",
    RES == 600 ~ "Otros",
    RES == 700 ~ "En procedimiento",
    TRUE ~ as.character(RES)))%>%
  ungroup()%>%  
  arrange(A_ENT, M_ENT) %>% 
  mutate(
    Fecha_str = paste(A_ENT, sprintf("%02d", M_ENT), sep = "-"),
    Fecha_factor = factor(Fecha_str, levels = unique(Fecha_str))
  )
# .groups = 'drop' es una buena práctica

etiquetas4 <- levels(RES_Mujeres_Mayores$Fecha_factor)
etiquetas_mostradas4 <- etiquetas[seq(1, length(etiquetas4), by = 3)]


ggplot(RES_Mujeres_Mayores, 
       aes(x = Fecha_factor, y = personas, color = Resolucion, group = Resolucion)) +
  geom_line(linewidth = 1) +  # Dibuja las líneas
  geom_point(size = 2) +      # Añade puntos en cada año
  labs(
    title = "Tendencia Mensual de Migrantes Mayores de Edad por Resolucion ",
    x = "Fecha",
    y = "Número de Personas",
    color = "Tipo de Resolucion"
  ) +
  scale_x_discrete(breaks=etiquetas_mostradas4) + 
  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 3)
  )


############NOTAAAAAAAAAAAAAAAA##################
#ESTA MAL EL DICCIONARIO
###############################


################################################
#S E P A R A C I O N DE M A Y O R E S Y M E N O R E S
################################################

RES_Hombres_Menores<- data_preparada %>%
  filter(SEX == 1)%>%
  filter(G_EDAD > 2)%>%
  filter(A_ENT>2019)%>%
  group_by(A_ENT,M_ENT,RES) %>% 
  summarise(personas = n(), .groups = 'drop')%>%
  mutate(Resolucion = case_when(
    RES == 101 ~ "Retorno Asistido",
    RES == 102 ~ "Deportacion",
    RES == 103 ~ "Retorno asistido de Menores",
    RES == 200 ~ "Oficio de Regularizacion",
    RES == 300 ~ "Oficio de salida definitiva del pais",
    RES == 400 ~ "Solicitud de Refugio",
    RES == 500 ~ "Abandono de PAM ",
    RES == 600 ~ "Otros",
    RES == 700 ~ "En procedimiento",
    TRUE ~ as.character(RES)))%>%
  ungroup()%>%  
  arrange(A_ENT, M_ENT) %>% 
  mutate(
    Fecha_str = paste(A_ENT, sprintf("%02d", M_ENT), sep = "-"),
    Fecha_factor = factor(Fecha_str, levels = unique(Fecha_str))
  )
# .groups = 'drop' es una buena práctica

etiquetas5 <- levels(RES_Hombres_Menores$Fecha_factor)
etiquetas_mostradas3 <- etiquetas[seq(1, length(etiquetas5), by = 3)]


ggplot(RES_Hombres_Menores, 
       aes(x = Fecha_factor, y = personas, color = Resolucion, group = Resolucion)) +
  geom_line(linewidth = 1) +  # Dibuja las líneas
  geom_point(size = 2) +      # Añade puntos en cada año
  labs(
    title = "Tendencia Mensual de Migrantes Menores de edad por Resolucion  ",
    x = "Fecha",
    y = "Número de Personas",
    color = "Tipo de Resolucion"
  ) +
  scale_x_discrete(breaks=etiquetas_mostradas3) + 
  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 3)
  )


RES_Mujeres_Menores<- data_preparada %>%
  filter(SEX == 2)%>%
  filter(G_EDAD <= 2)%>%
  filter(A_ENT>2019)%>%
  group_by(A_ENT,M_ENT,RES) %>% 
  summarise(personas = n(), .groups = 'drop')%>%
  mutate(Resolucion = case_when(
    RES == 101 ~ "Retorno Asistido",
    RES == 102 ~ "Deportacion",
    RES == 103 ~ "Retorno asistido de Menores",
    RES == 200 ~ "Oficio de Regularizacion",
    RES == 300 ~ "Oficio de salida definitiva del pais",
    RES == 400 ~ "Solicitud de Refugio",
    RES == 500 ~ "Abandono de PAM ",
    RES == 600 ~ "Otros",
    RES == 700 ~ "En procedimiento",
    TRUE ~ as.character(RES)))%>%
  ungroup()%>%  
  arrange(A_ENT, M_ENT) %>% 
  mutate(
    Fecha_str = paste(A_ENT, sprintf("%02d", M_ENT), sep = "-"),
    Fecha_factor = factor(Fecha_str, levels = unique(Fecha_str))
  )
# .groups = 'drop' es una buena práctica

etiquetas4 <- levels(RES_Mujeres_Menores$Fecha_factor)
etiquetas_mostradas4 <- etiquetas[seq(1, length(etiquetas4), by = 3)]


ggplot(RES_Mujeres_Menores, 
       aes(x = Fecha_factor, y = personas, color = Resolucion, group = Resolucion)) +
  geom_line(linewidth = 1) +  # Dibuja las líneas
  geom_point(size = 2) +      # Añade puntos en cada año
  labs(
    title = "Tendencia Mensual de Migrantes Menores de Edad por Resolucion (Mensual)",
    x = "Fecha",
    y = "Número de Personas",
    color = "Tipo de Resolucion"
  ) +
  scale_x_discrete(breaks=etiquetas_mostradas4) + 
  
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 3)
  )


##############################
#AGREGAR TIEMPO EN DETENCION 
################################

tiempo_detencion <- data_preparada %>%
  mutate(
    Fecha_Entrada = ym(paste(A_ENT, M_ENT, sep = "-")), 
    Fecha_Salida = ym(paste(A_SAL, M_SAL, sep = "-")),
    TIEMPO_DETENCION = Fecha_Salida - Fecha_Entrada)

detencion <- tiempo_detencion %>%
  group_by(TIEMPO_DETENCION)%>%
  summarise(Personas = n())

#############################
## AGRUPAR NACIONALIDADES
#############################
grupos_nacionalidad <- data_preparada%>%
  filter(A_ENT > 2019)%>%
  group_by(CONT,NAC)%>%
  summarise(personas=n())%>%
  arrange(CONT,personas)

ggplot(grupos_nacionalidad, 
       aes(y = personas, 
           x = reorder_within(NAC, personas, CONT),  # Reordena NAC por personas DENTRO de CONT
           fill = CONT)) + # 'fill' da color a las barras (aunque es opcional aquí)
  
  geom_col(show.legend = FALSE) +  # geom_col() es para barras con valor Y
  
  scale_x_reordered() + # Esto limpia las etiquetas del eje X
  
  facet_wrap(~ CONT, scales = "free") + # Paneles separados por Continente
  
  labs(
    title = "Personas por Nacionalidad y Continente (Desde 2020)",
    x = "Nacionalidad",
    y = "Número de Personas"
  ) +
  theme_minimal() +
  theme(
    # Gira las etiquetas del eje X para que sean legibles
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 8),
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

# 1. América del Norte
codigos_america_norte <- c(145, 209, 213, 221, 223, 260)

# 2. América Central
codigos_america_central <- c(208, 215, 220, 225, 229, 234, 235)

# 3. Islas del Caribe
codigos_islas_caribe <- c(201, 202, 205, 206, 207, 212, 216, 218, 222, 224, 228, 
                          230, 233, 238, 239, 240, 242, 243, 245, 246, 248, 249, 
                          251, 252, 253)

# 4. América del Sur
codigos_america_sur <- c(204, 210, 211, 214, 217, 219, 226, 227, 231, 236, 
                         237, 244, 247, 250)

# 5. Europa
codigos_europa <- c(138, 241, 401, 402, 403, 405, 407, 408, 409, 410, 411, 
                    412, 413, 414, 415, 416, 417, 418, 419, 420, 421, 422, 
                    423, 424, 425, 426, 427, 428, 429, 430, 431, 433, 434, 
                    435, 436, 437, 438, 439, 440, 441, 442, 443, 444, 445, 
                    446, 447, 452, 453)

# 6. Asia
codigos_asia <- c(301, 302, 303, 304, 305, 306, 307, 308, 309, 312, 313, 
                  315, 316, 318, 321, 322, 323, 325, 326, 327, 328, 329, 
                  330, 331, 332, 333, 334, 335, 337, 338, 339, 340, 341, 
                  342, 343, 344, 345, 346, 347, 348, 349, 350, 351, 352, 
                  353, 354, 355, 356, 357, 358)

# 7. Oceanía
codigos_oceania <- c(501, 503, 505, 507, 512, 513, 514, 516, 517, 520, 522, 
                     523, 524, 526, 527, 528, 530, 531, 532, 533, 534, 535)

# 8. África
codigos_africa <- c(101, 102, 104, 105, 106, 107, 108, 109, 112, 113, 114, 
                    115, 116, 117, 118, 119, 120, 121, 122, 123, 124, 125, 
                    126, 127, 128, 129, 130, 133, 134, 135, 136, 137, 139, 
                    140, 141, 142, 143, 147, 148, 149, 150, 151, 152, 153, 
                    154, 160, 161, 162, 164, 165, 167, 168, 169, 170, 171, 
                    172)

# 9. Apátridas
codigos_apatrida <- c(999)

mayor_grupo_nacionalidad <- grupos_nacionalidad%>%
  mutate(categoria_id = case_when(
    NAC %in% codigos_america_norte   ~ 1,
    NAC %in% codigos_america_central ~ 2,
    NAC %in% codigos_islas_caribe    ~ 3,
    NAC %in% codigos_america_sur     ~ 4,
    NAC %in% codigos_europa          ~ 5,
    NAC %in% codigos_asia            ~ 6,
    NAC %in% codigos_oceania         ~ 7,
    NAC %in% codigos_africa          ~ 8,
    NAC %in% codigos_apatrida        ~ 9,
    TRUE                                  ~ 99 # 99 = No especificado
  ),
  
  # Crear la columna con los Nombres (generalmente más útil)
  categoria_nombre = case_when(
    NAC %in% codigos_america_norte   ~ "América del Norte",
    NAC %in% codigos_america_central ~ "América Central",
    NAC %in% codigos_islas_caribe    ~ "Islas del Caribe",
    NAC %in% codigos_america_sur     ~ "América del Sur",
    NAC %in% codigos_europa          ~ "Europa",
    NAC %in% codigos_asia            ~ "Asia",
    NAC %in% codigos_oceania         ~ "Oceanía",
    NAC %in% codigos_africa          ~ "África",
    NAC %in% codigos_apatrida        ~ "Apátrida",
    TRUE                                  ~ "No especificado"
  ))


1
4306
2
781927
3
162117
4
533058
5
5361
6
58282
7
104
8
68928
9
53

#Ajustar la escala para no verse tan disparado 
#Tendencia mensual 
#Pendiente variables de interes
#Pendiente seleccionar nacionalidades de interes


#Checar si son acompanados o no , y ver si son hombres o mujeres

#Objetivo 



#Trabajaremos el continente, america del sur, america del centro y america central
#Tomar de manera anual y a partir del 2020
#La variable que queremos modelar es la de acompanamiento
#Es la variable dependiente

#El modelo logistico arroja coeficientes que probabilidad hay de viajar solo y acompanado 
#



----

#-----------------------------------
# 01. LIBRERÍAS
#-----------------------------------
# install.packages("pacman") # Descomentar si no tienes pacman
pacman::p_load(
  readr,      # Para leer archivos CSV
  dplyr,      # Para manipulación de datos
  tidyverse,  # Colección de paquetes
  broom       # Para "limpiar" los resultados del modelo
)

#-----------------------------------------------
# 02. EXTRACCIÓN Y CARGA DE DATOS
#-----------------------------------------------

archivos <- c(
  "C:/Users/DELL/Desktop/Nueva carpeta/BD_PerSitIrreg_2020.csv",
  "C:/Users/DELL/Desktop/Nueva carpeta/BD_PerSitIrreg_2021.csv",
  "C:/Users/DELL/Desktop/Nueva carpeta/BD_PerSitIrreg_2022.csv",
  "C:/Users/DELL/Desktop/Nueva carpeta/BD_PerSitIrreg_2023.csv"
)

# Cargar y apilar todos los archivos CSV
data_completa <- map_dfr(archivos, read_csv)

print("--- Datos cargados ---")
glimpse(data_completa)


#-----------------------------------------------------------------
# 03. CREACIÓN DE VARIABLES 
#-----------------------------------------------------------------

data_para_modelo <- data_completa %>%
  filter(A_ENT != 2019) %>%
  mutate(
    
    # 1. Variable Dependiente: 'solo' (basada en COND_VIAJ)
    solo = case_when(
      COND_VIAJ == 1 ~ 0,  # 1 = Acompañado
      COND_VIAJ == 2 ~ 1,  # 2 = Solo
      COND_VIAJ == 3 ~ 1,  # 3 = No Aplica (se agrupa con Solo)
      TRUE ~ NA_real_
    ),
    
    # 2. Predictor: 'Sexo' 
    Sexo = case_when(
      SEX == 1 ~ "Hombre",
      SEX == 2 ~ "Mujer",
      TRUE ~ NA_character_
    ),
    
    # 3. Predictor: 'Anio' 
    Anio = as.factor(A_ENT),
    
    # 4. PREDICTOR : 'Continente' 
    Continente = case_when(
      CONT == 1 ~ "América del Norte",
      CONT == 2 ~ "América Central",
      CONT == 3 ~ "Islas del Caribe",
      CONT == 4 ~ "América del Sur",
      CONT == 5 ~ "Europa",
      CONT == 6 ~ "Asia",
      CONT == 7 ~ "Oceanía",
      CONT == 8 ~ "África",
      CONT == 9 ~ "Apátridas",
      CONT == 99 ~ "No especificado",
      TRUE ~ NA_character_
    ),
    
    # 5. PREDICTOR: 'menor_de_edad' 
    menor_de_edad = case_when(
      G_EDAD == 1 | G_EDAD == 2 ~ 1,  # Menor de Edad
      G_EDAD == 3 ~ 0,                # Mayor de Edad
      TRUE ~ NA_real_ 
    ),
    
    # 6. Predictor: 'Tipo_PAM' 
    Tipo_PAM = case_when(
      PAM == 1 ~ "Presentada",
      PAM == 2 ~ "Canalizada",
      TRUE ~ NA_character_
    )
  )

#-----------------------------------------------
# 04. FILTRADO FINAL Y PREPARACIÓN (¡SECCIÓN ACTUALIZADA!)
#-----------------------------------------------


data_filtrada_previa <- data_para_modelo %>%
  select(
    solo,
    Sexo,
    Anio,
    Continente, # <-- Variable nueva
    menor_de_edad,
    Tipo_PAM
  ) %>%
  drop_na() # Elimina filas donde falte CUALQUIERA de estas variables

if (nrow(data_filtrada_previa) > 0) {
  top_continent <- data_filtrada_previa %>%
    count(Continente, sort = TRUE) %>%
    slice(2) %>%
    pull(Continente)
  
  print(paste("Se usará el continente más frecuente como referencia:", top_continent))
} else {
  top_continent <- top_continent # Valor por defecto si no hay datos
  print(paste("ADVERTENCIA: No hay datos, se usará",top_continent, "como referencia por defecto."))
}


# 3. Convertir a factores y establecer referencias
data_filtrada <- data_filtrada_previa %>%
  mutate(
    Sexo = as.factor(Sexo),
    Continente = as.factor(Continente),
    Tipo_PAM = as.factor(Tipo_PAM),
    
    # Establecer el grupo base para cada variable
    Sexo = relevel(Sexo, ref = "Hombre"),
    Anio = relevel(Anio, ref = "2020"),
    Tipo_PAM = relevel(Tipo_PAM, ref = "Presentada"),
    Continente = relevel(Continente, ref = top_continent) # Referencia hacia el grupo mayor
  )

# Revisar que los datos estén listos y limpios
print("--- Vistazo a los datos filtrados y listos ---")
glimpse(data_filtrada)
print("--- Conteo de Hombres y Mujeres en datos filtrados ---")
table(data_filtrada$Sexo, useNA = "ifany")


#-----------------------------------------------
# 05. CONSTRUCCIÓN DEL MODELO LOGÍSTICO (¡SECCIÓN ACTUALIZADA!)
#-----------------------------------------------

# Validar que tengamos suficientes datos
if(nrow(data_filtrada) > 100) { 
  
  print("Construyendo el modelo logístico (glm)...")
  
  modelo_final_glm <- glm(
    
    solo ~ Sexo + Anio + menor_de_edad + Tipo_PAM + Continente,
    
    data = data_filtrada,
    family = binomial(link = "logit")
  )
  

  print("--- Resumen del Modelo (Log-Odds) ---")
  print(summary(modelo_final_glm))
  
  
  print(
    tidy(modelo_final_glm, exponentiate = TRUE, conf.int = TRUE)
  )
  
} else {
  print("ERROR: No quedaron suficientes datos después de filtrar.")
  print("Revisa tus filtros o los datos de entrada.")
  print(paste("Total de filas después de filtrar:", nrow(data_filtrada)))
}

# --- Fin del Script ---
