## Análisis de defunciones por homicidios en 2024 ##
## Script elaborado por Marietha Pérez Arellano
## Segunda parte de la prueba técnica 

## Paquetes ## ----
library(pacman)
p_load(tidyverse, arrow, readxl, sf) # Un paquete para gestionar y analizar los datos, arrow para leer la base parquet, readr para leer el xls con datos agregados de población por entidad y sf para el los datos georeferenciados.

## Bases ## ----
# En la carpeta de 01_datos ya están listas las bases en formato parquet, filtradas por tipo de defunción = 2 (presunto homicidio), con las variables de sexo, grupo de edad, parentesco y entidad en la que ocurrió la defunción.
# Convertí el dbf en parquet por lo pesado del dbf. Lo hice con el script de python "convert_defun.py" que también está en el proyecto. Con este script, ejecutado desde la terminal, se creó la base "DEFUN24_TIPO2.parquet" que es la que leo:


### Base para análisis exploratorio de defunciones en 2024----
defun_24 <- read_parquet("01_datos/DEFUN24_TIPO2.parquet")

# Renombré con las categorías de Edad agrupada, sexo (desde el documento de descripción de la base) y parentesco (que vi desde la terminal con el código  
# python - <<END
# > from dbfread import DBF
# > 
#   > parentesco = DBF("/Users/mariethaperezarellano/Documents/homicidios_2024/01_datos/PARENTESCO.dbf")
# > 
#   > print("Códigos y categorías de parentesco:")
# > for record in parentesco:
#   >     print(record)
# > END
# 

defun_24 <- defun_24 %>% 
  mutate(parentesco_agresor = case_when(PAR_AGRE == "1" ~ "Padre",
                                        PAR_AGRE == "2" ~ "Madre",
                                        PAR_AGRE == "3" ~ "Hermano",
                                        PAR_AGRE == "4" ~ "Hermana",
                                        PAR_AGRE == "5" ~ "Hijo", 
                                        PAR_AGRE == "6" ~ "Hija",
                                        PAR_AGRE == "9" ~ "Nieto",
                                        PAR_AGRE == "11" ~ "Esposo, Cónyuge",
                                        PAR_AGRE == "12" ~ "Esposa, Cónyuge",
                                        PAR_AGRE == "13" ~ "Tío",
                                        PAR_AGRE == "15" ~ "Sobrino",
                                        PAR_AGRE == "17" ~ "Primo",
                                        PAR_AGRE == "31" ~ "Yerno",
                                        PAR_AGRE == "33" ~ "Cuñado",
                                        PAR_AGRE == "37" ~ "Padrastro",
                                        PAR_AGRE == "45" ~ "Concubino, compañero",
                                        PAR_AGRE == "51" ~ "Ex esposo",
                                        PAR_AGRE == "66" ~ "Conocido",
                                        PAR_AGRE == "67" ~ "Vecino", 
                                        PAR_AGRE == "68" ~ "Amigo",
                                        PAR_AGRE == "70" ~ "Otro familiar",
                                        PAR_AGRE == "71" ~ "Sin parentesco",
                                        PAR_AGRE == "99" ~ "No especificado"),
         Sexo = case_when(SEXO == "1" ~ "Hombre",
                          SEXO == "2" ~ "Mujer",
                          SEXO == "9" ~ "No Especificado"),
         Edad = case_when(EDAD_AGRU == "01" ~ "Menor de un año",
                          EDAD_AGRU == "02" ~ "De un año",
                          EDAD_AGRU == "03" ~ "De 2",
                          EDAD_AGRU == "04" ~ "De 3",
                          EDAD_AGRU == "05" ~ "De 4",
                          EDAD_AGRU == "06" ~ "De 5 a 9",
                          EDAD_AGRU == "07" ~ "De 10 a 14",
                          EDAD_AGRU == "08" ~ "De 15 a 19",
                          EDAD_AGRU == "09" ~ "De 20 a 24",
                          EDAD_AGRU == "10" ~ "De 25 a 29",
                          EDAD_AGRU == "11" ~ "De 30 a 34",
                          EDAD_AGRU == "12" ~ "De 35 a 39",
                          EDAD_AGRU == "13" ~ "De 40 a 44",
                          EDAD_AGRU == "14" ~ "De 45 a 49",
                          EDAD_AGRU == "15" ~ "De 50 a 54",
                          EDAD_AGRU == "16" ~ "De 55 a 59",
                          EDAD_AGRU == "17" ~ "De 60 a 64",
                          EDAD_AGRU == "18" ~ "De 65 a 69",
                          EDAD_AGRU == "19" ~ "De 70 a 74",
                          EDAD_AGRU == "20" ~ "De 75 a 79",
                          EDAD_AGRU == "21" ~ "De 80 a 84",
                          EDAD_AGRU == "22" ~ "De 85 a 89",
                          EDAD_AGRU == "23" ~ "De 90 a 94",
                          EDAD_AGRU == "24" ~ "De 95 a 99",
                          EDAD_AGRU == "25" ~ "De 100 a 104",
                          EDAD_AGRU == "30" ~ "No especificada"
         ))

### Base con número total de habitantes en 2020 por entidad para referencia poblacional, que es solo una parte del análisis---- 

# Como quería calcular la tasa de presuntos homicidios por entidad, descargué los datos agregados de 2020. 

poblacion <- read_excel("01_datos/Poblacion_01.xlsx", 
                        skip = 6)

poblacion <- poblacion %>% 
  filter(!is.na(Total)) %>% 
  select(-`Grupo quinquenal de edad`) # Limpié las filas y variables medio nadaqueverientas.

# Le asigné clave de entidad, de acuerdo con el catálogo para juntar con defunciones.
dict_entidades <- tibble(
  CVE_ENT = c("01","02","03","04","05","06","07","08","09","10",
              "11","12","13","14","15","16","17","18","19","20",
              "21","22","23","24","25","26","27","28","29","30",
              "31","32","33","88","99"),
  ENTIDAD = c("AGUASCALIENTES","BAJA CALIFORNIA","BAJA CALIFORNIA SUR","CAMPECHE",
              "COAHUILA DE ZARAGOZA","COLIMA","CHIAPAS","CHIHUAHUA","CIUDAD DE MÉXICO",
              "DURANGO","GUANAJUATO","GUERRERO","HIDALGO","JALISCO","MÉXICO",
              "MICHOACÁN DE OCAMPO","MORELOS","NAYARIT","NUEVO LEÓN","OAXACA",
              "PUEBLA","QUERÉTARO","QUINTANA ROO","SAN LUIS POTOSÍ","SINALOA",
              "SONORA","TABASCO","TAMAULIPAS","TLAXCALA","VERACRUZ DE IGNACIO DE LA LLAVE",
              "YUCATÁN","ZACATECAS","ESTADOS UNIDOS DE NORTEAMÉRICA",
              "ENTIDAD NO APLICA","ENTIDAD NO ESPECIFICADA")
)

dict_entidades <- dict_entidades %>%
  mutate(
    ENTIDAD_NORM = str_to_upper(ENTIDAD) %>% 
      str_replace_all("Á","A") %>%
      str_replace_all("É","E") %>%
      str_replace_all("Í","I") %>%
      str_replace_all("Ó","O") %>%
      str_replace_all("Ú","U") %>%
      str_replace_all("Ñ","N")
  )

poblacion <- poblacion %>%
  mutate(
    ENTIDAD_NORM = str_to_upper(`Entidad federativa`) %>%
      str_replace_all("Á","A") %>%
      str_replace_all("É","E") %>%
      str_replace_all("Í","I") %>%
      str_replace_all("Ó","O") %>%
      str_replace_all("Ú","U") %>%
      str_replace_all("Ñ","N")
  )


poblacion <- poblacion %>%
  left_join(dict_entidades %>% select(CVE_ENT, ENTIDAD_NORM),
            by = "ENTIDAD_NORM")


# Y luego junté esa base de población por entidad con la de defunciones para tener referencia para análisis de tasa.

defun_ent <- defun_24 %>%
  group_by(ENT_OCURR) %>%
  summarise(defunciones = n(), .groups = "drop")  # Me quedo con totales por entidad

para_tasas <- poblacion %>%
  left_join(defun_ent, by = c("CVE_ENT" = "ENT_OCURR")) %>% 
  select(CVE_ENT, ENTIDAD_NORM, defunciones, Total) %>% 
  filter(!is.na(CVE_ENT)) # Junto las bases 

para_tasas <- para_tasas %>% 
  mutate(
    tasa_100k = (defunciones/Total) * 100000) # Calculé la tasa de presuntos homicidios por cada 100k habitantes por entidad

# Y como tenía la idea de que la mejor forma de visualizar la variación en las tasas es con un mapa, descargué los datos georeferenciados del inegi y metí los archivos correspondientes a cada entidad en la carpeta de datos, para su acceso más fácil.

ent <- st_read("01_datos/00ent.shp") %>% 
  select(CVE_ENT, geometry) # Las leo

para_tasas <- para_tasas %>% 
  left_join(ent, by = c("CVE_ENT")) # Las uno

para_tasas <- st_as_sf(para_tasas) ## Ya que lo uní, le aviso que se trata de un shapefile para que lea la geometría de cada entidad.

write_csv(hom, "01_datos/defunciones_procesadas.csv")
st_write(para_tasas, "01_datos/tasas_con_shp.gpkg", delete_layer = TRUE)

## Análisis exploratorio----

# Me di cuenta de que iba a estar medio difícil comunicar las diferencias por edad de la víctima si tomaba como categorías los grupos de edad que propone el INEGI (que son los del case_when de arriba). Entonces tomé los grupos propuestos en la parte 1 de la prueba y categoricé con esos mismos. 

# Presuntos homicidios diferenciados por sexo, rango de edad y parentesco

hom <- defun_24 %>% 
  mutate(grupos_edad = case_when(EDAD_AGRU %in% c("01", "02", "03","04","05") ~ "Infancias",
                                 EDAD_AGRU %in% c("06", "07") ~ "Adolescentes",
                                 EDAD_AGRU %in% c("08", "09", "10", "11") ~ "Jóvenes",
                                 EDAD_AGRU %in% c("12", "13", "14", "15", "16") ~ "Adultos",
                                 EDAD_AGRU %in% c("17","18","19","20","21","22","23","24","25","26","26","29","29") ~ "Adultos Mayores",
                                 TRUE ~ "No especificada")) %>% 
  select(ENT_OCURR, Sexo, grupos_edad, parentesco_agresor)

### Análisis general ----

# El plan es ver: sí la tasa por entidad, pero también entender las diferencias que hay en la distribución de presuntos homicidios distinguiendo por sexo de la víctima, rango de edad en la que se encontraba, y parentesco de la persona agresora.

# Para facilitar el análisis, también bajé el número de categorías de agresorxs. Agrupé en 4 categorías, más la de parentesco no especificado. Esta última es la que tiene más observaciones (muchas más), pero de cualquier forma me pareció que valía la pena observar, de entre los casos en donde sí se conoció el parentesco, cuál era la distribución.

hom <- hom %>% 
  mutate(tipo_agresor = case_when(parentesco_agresor %in% c("Padre", "Madre", "Hijo", "Hija", "Hermano", "Hermana", "Tío", "Nieto", "Sobrino", "Primo", "Yerno", "Cuñado", "Padrastro", "Otro familiar") ~ "Familiar",
                                  parentesco_agresor %in% c("Esposo, Cónyuge", "Esposa, Cónyuge", "Concubino, compañero", "Ex esposo") ~ "Pareja",
                                  parentesco_agresor %in% c("Conocido", "Vecino", "Amigo") ~ "Conocido",
                                  parentesco_agresor == "Sin parentesco" ~ "Sin parentesco",
                                  parentesco_agresor == "No especificado" ~ "No especificado")) 


# Totales por sexo:

totales_sexo <- hom %>% 
  filter(Sexo != "No especificado") %>% 
  summarise(
    total_hombres = sum(Sexo == "Hombre"),
    total_mujeres = sum(Sexo == "Mujer")
  )

totales_sexo

hom %>% 
  filter(Sexo != "No especificado") %>% 
  count(Sexo, name = "total") %>% 
  mutate(prop = total / sum(total))

# Totales por grupo de edad:

totales_edad <- hom %>% 
  filter(grupos_edad != "No especificada") %>% 
  count(grupos_edad, name = "total")


# Tabla cruzada:

edad_sexo <- hom %>% 
  filter(Sexo != "No especificado",
         grupos_edad != "No especificada") %>% 
  count(Sexo, grupos_edad, name = "total") %>% 
  mutate(prop = total / sum(total))

edad_sexo

hom %>% 
  count(Sexo, tipo_agresor, name = "total") %>% 
  mutate(prop = total / sum(total))

#### Análisis 1: Cómo cambia el tipo de agresor por sexo de la persona----

## Visualización considerando tipo de agresor

por_tipo <- hom %>% 
  filter(tipo_agresor != "No especificado",
         Sexo != "No Especificado") %>% 
  group_by(Sexo, tipo_agresor) %>%
  summarise(total = n(), .groups = "drop") %>%
  group_by(Sexo) %>%
  mutate(prop = total*100 / sum(total)) %>%  # prop solo considerando los filtrados
  ungroup() %>% 
  ggplot(aes(x = Sexo, y = total, fill = tipo_agresor)) +
  geom_col(position = "fill") +
  geom_text(aes(label = paste0(round(prop,1), "%")),
            stat = "identity",
            position = position_fill(vjust = 0.5),
            size = 15) +
  scale_fill_manual(values = c("Pareja" = "#a86487",
                               "Familiar" = "#cc8084",
                               "Conocido" = "#6eacb7",
                               "Sin parentesco" = "#bbb1bd")) +
  labs(
    title = "Distribución del tipo de agresor por sexo de la víctima",
    x = "Sexo",
    y = "Porcentaje",
    fill = "Tipo de agresor") +
  theme_minimal() +
  theme(axis.text.y = element_blank(),
        axis.text.x = element_text(size = 35),
        axis.title = element_text(size = 35),
        title = element_text(size = 35),
        legend.text = element_text(size = 35)) 

ggsave("03_vis/Proporción por tipo de agresor (sin no especificado).png", plot = por_tipo,
       height = 20,
       width = 25,
       dpi = 300)


### Análisis 2:  Cómo cambia el tipo de agresor por grupo de edad y sexo.

hom %>% 
  filter(grupos_edad != "No especificada") %>% 
  mutate(
    grupos_edad = factor(
      grupos_edad,
      levels = c("Infancias", "Adolescentes", "Jóvenes", "Adultos",
                 "Adultos Mayores"))) %>% 
  group_by(grupos_edad, tipo_agresor, Sexo) %>%
  summarise(total = n(), .groups = "drop") %>% 
  group_by(grupos_edad) %>%
  mutate(prop = total*100 / sum(total)) %>%  # prop solo considerando los filtrados
  ungroup()


edad_sexo <- hom %>%
  filter(tipo_agresor != "No especificado",
         grupos_edad != "No especificada",
         Sexo != "No especificado") %>%
  mutate(grupos_edad = factor(grupos_edad,
                              levels = c("Infancias", "Adolescentes", "Jóvenes", "Adultos", "Adultos Mayores"))) %>%
  group_by(Sexo, grupos_edad, tipo_agresor) %>%
  summarise(total = n(), .groups = "drop") %>%
  group_by(Sexo, grupos_edad) %>%
  mutate(prop = total*100 / sum(total)) %>%
  ungroup() %>%
  ggplot(aes(x = prop, y = grupos_edad, fill = tipo_agresor)) +
  geom_col(position = "stack") +
  geom_text(aes(label = paste0(round(prop,1), "%")),
            position = position_stack(vjust = 0.5), size = 15) +
  facet_wrap(~ Sexo) +
  scale_fill_manual(values = c("Pareja" = "#a86487",
                               "Familiar" = "#cc8084",
                               "Conocido" = "#6eacb7",
                               "Sin parentesco" = "#bbb1bd")) +
  labs(title = "Distribución del tipo de agresor por grupo de edad y sexo",
       x = "Porcentaje", y = "Grupo de edad", fill = "Tipo de agresor") +
  theme_minimal() +
  theme(axis.text = element_text(size = 30),
        axis.title = element_text(size = 30),
        title = element_text(size = 30, face = "bold"),
        strip.text = element_text(size = 25, face = "bold"),
        legend.position = "bottom",
        legend.text = element_text(size = 35))

ggsave("03_vis/Proporción por tipo de agresor por edad y sexo (sin no especificado).png", plot = edad_sexo,
       height = 25,
       width = 45,
       dpi = 300)

### Análisis 3: tasa de presuntos homicidios por cada 100k habitantes por entidad----

mapa_tasa <- para_tasas %>% 
ggplot() +
  geom_sf(aes(fill = tasa_100k), color = "white") +
  scale_fill_gradient(
    low = "#F0EEEE",
    high = "#80146E",
    breaks = seq(20, 100, by = 20)
  ) +
  theme_minimal() +
  labs(title = "Presuntos homicidios por entidad",
        subtitle = "Tasa por cada 100 000 habitantes",
        fill = "Homicidios") +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    legend.key.height = unit(5, "cm"), 
    legend.key.width  = unit(2, "cm"),
    title = element_text(size = 40),
    legend.text = element_text(size = 40),
    legend.title = element_text(size = 40,margin = margin(b = 10))
  )

ggsave("03_vis/Tasa de homicidios por cada 100 000 habitantes.png", plot = mapa_tasa,
       height = 30,
       width = 35,
       dpi = 300)


