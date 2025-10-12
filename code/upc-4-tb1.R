library(tidyverse)
library(lubridate)

# ---------------------------------------------------------------
#                       CARGAR DATOS
# ---------------------------------------------------------------

# Lectura de datos
hotel_data <- read_csv(".hotel_bookings_raw.csv")


# ---------------------------------------------------------------
#                       INSPECCIONAR DATOS
# ---------------------------------------------------------------

#Visualizar los datos y sus tipos
view(hotel_data)

str(hotel_data)


# Transformacion de datos
hotel_data <- hotel_data %>% 
  mutate(
    hotel = as_factor(hotel),
    is_canceled = as_factor(ifelse(as.numeric(is_canceled), "Si", "No")),
    is_repeated_guest = as_factor(ifelse(is_repeated_guest, "Si", "No")),
    arrival_date_month = as_factor(arrival_date_month),
    meal = as_factor(meal),
    country = as_factor(country),
    market_segment = as_factor(market_segment),
    distribution_channel = as_factor(distribution_channel),
    reserved_room_type = as_factor(reserved_room_type),
    assigned_room_type = as_factor(assigned_room_type),
    deposit_type = as_factor(deposit_type),
    customer_type = as_factor(customer_type),
    reservation_status = as_factor(reservation_status),
    agent = as_factor(agent),
    company = as_factor(agent)
  )


# ---------------------------------------------------------------
#                        PRE-PROCESAMIENTO
# ---------------------------------------------------------------


# ----Resumir Estadísticas Básicas----

# Hallaremos datos de resumen de las variables numericas

# Fruncion para el coeficiente de asimetria de fisher
skew_val <- function(x){
  s <- sd(x)
  m <- mean(x)
  n <- length(x)
  n/((n-1)*(n-2)) * sum((x-m)^3) / (s^3)
}

# Funcion de formateo
format_num <- function(x) formatC(x, format = "f", digits = 3, big.mark = ",", decimal.mark = ".")

# Funcion de resumen
resumen_var <- function(x) {
  data.frame(
    mean = format_num(mean(x, na.rm = TRUE)),
    median = format_num(median(x, na.rm = TRUE)),
    sd = format_num(sd(x, na.rm = TRUE)),
    p25 = format_num(quantile(x, 0.25, na.rm = TRUE)),
    p75 = format_num(quantile(x, 0.75, na.rm = TRUE)),
    asimetria = format_num(skew_val(x[!is.na(x)])),
    minimo = min(x, na.rm = TRUE),
    maximo = max(x, na.rm = TRUE),
    IQR = format_num(quantile(x, 0.75, na.rm = TRUE) - quantile(x, 0.25, na.rm = TRUE)),
    CV = format_num(sd(x, na.rm = TRUE)*100/mean(x, na.rm = TRUE)),
    n = length(x)
  )
}

# Resumir
hotel_data %>% 
  summarise(across(where(is.numeric), resumen_var, .names = "{.col}")) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "valores") %>% 
  unnest_wider(valores) %>% 
  view()


# ----Identificación de Datos Faltantes----

# Verificamos valores NA y los campos con valores NA
colSums(is.na(hotel_data))[colSums(is.na(hotel_data)) > 0]


# ----Tratamiento de Datos Faltantes----

# Mediante el metodo de imputación rellenamos los valores faltantes con mediana
hotel_data <- hotel_data %>%
  mutate(across(where(is.numeric),
                ~ replace_na(.x, median(.x, na.rm = TRUE))))

#Buscamos valores NULL o Undefined
sapply(hotel_data, function(col) sum(col %in% c("Undefined","NULL"), na.rm = TRUE)) %>%
.[. > 0] %>%
  {cat(sprintf("%-25s | %s\n", names(.), .))}

#revisamos si hay valores Na
colSums(is.na(hotel_data))[colSums(is.na(hotel_data)) > 0]


# Notamos que segun la informacion los valores undefined de la columna meal
# es lo mismo que el valor SC
hotel_data <- hotel_data %>% 
  mutate(
    meal = ifelse(as.character(meal) == "Undefined", "SC", as.character(meal)),
    meal = as.factor(meal)
  )

levels(hotel_data$country)
levels(hotel_data$agent)
levels(hotel_data$company)
hotel_data %>% filter(country == "NULL")

#Segun la informacion del dataset los valores NULL  en agent y company representan que el ususario lo hizo por si mismo yq ue
#deben ser considerados NotApplicable
hotel_data$agent <- ifelse(hotel_data$agent == "NULL","NotApplicable",hotel_data$agent)
hotel_data$company <- ifelse(hotel_data$company == "NULL","NotApplicable",hotel_data$company)
hotel_data$agent <- as.factor(hotel_data$agent)
hotel_data$company <- as.factor(hotel_data$company)

#Los valores categoricos de market_segment,distribution_channel y country se decidio eliminarlso al ser una pequeña cantidad de datos
hotel_data <- hotel_data %>% filter(market_segment != "Undefined")
hotel_data <- hotel_data %>% filter(distribution_channel != "Undefined")
hotel_data <- hotel_data %>% filter(country != "NULL")

#Buscamos valores NULL o Undefined
sapply(hotel_data, function(col) sum(col %in% c("Undefined","NULL"), na.rm = TRUE)) %>%
  .[. > 0] %>%
  {cat(sprintf("%-25s | %s\n", names(.), .))}
#Como se puede observar ya no hay

# ----Detectar Outliers----

# Identificar la cantida de outliers por variable
is_outlier <- function(x){
  p25 <- quantile(x, 0.25)
  p75 <- quantile(x, 0.75)
  IQR <- p75 - p25
  li <- p25 - 1.5*IQR
  ls <- p75 + 1.5*IQR
  sum(x < li | x > ls)
}

hotel_data %>% 
  select(lead_time,
         adr, days_in_waiting_list) %>% 
  summarise(across(where(is.numeric), is_outlier)) %>% 
  pivot_longer(everything(), names_to = "Variable", values_to = "Cantidad")

# ----Tratamiento de Outliers----

cap_iqr <- function(x) {
  if (!is.numeric(x)) return(x)
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  li <- q1 - 1.5 * iqr
  ls <- q3 + 1.5 * iqr
  x <- pmin(pmax(x, li), ls)
  x
} 

hotel_data_w <- hotel_data %>%
  mutate(across(c(lead_time, adr, days_in_waiting_list), cap_iqr))

count_outliers <- function(x){
  if(!is.numeric(x)) return(NA_integer_)
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  li <- q1 - 1.5 * iqr
  ls <- q3 + 1.5 * iqr
  sum(x < li | x > ls, na.rm = TRUE) 
} 

hotel_data_w %>%
  summarise(across(c(lead_time,
                     adr, days_in_waiting_list), count_outliers)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "outliers") %>%
  arrange(desc(outliers)) %>% 
  print(n = 50)


# ---------------------------------------------------------------
#                       VISUALIZACIONES
# ---------------------------------------------------------------

# ----Cantidad de reservas por hotel----

hotel_data_w %>% 
  count(hotel, name = "cantidad_reservas") %>%  
  ggplot(aes(x = hotel, y = cantidad_reservas, fill = hotel)) +
  geom_col(width = 0.6) +                     
  geom_text(aes(label = cantidad_reservas),    
            vjust = -0.5,                     
            size = 5,                         
            fontface = "bold") +                
  labs(title = "Reservas por tipo de hotel",
       x = "Tipo de hotel",
       y = "Número de reservas") +
  theme_classic() +
  theme(legend.position = "none")


# ----Cantidad de demanda durante el tiempo----

month_levels <- c("January","February","March","April","May","June",
                  "July","August","September","October","November","December")

hotel_data_w <- hotel_data_w %>% 
  mutate(
    arrival_date_month = factor(arrival_date_month, levels = month_levels),
    month_date = make_date(
      year = arrival_date_year,
      month = as.integer(match(arrival_date_month, month_levels)),
      day = 1
    )
  )

hotel_data_w %>% 
  count(month_date, name = "reservas") %>% 
  ggplot(aes(x = month_date, y = reservas)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "darkred", size = 2) +
  labs(title = "Demanda de reservas a lo largo del tiempo",
       x = "Fecha (año y mes)",
       y = "Número de reservas") +
  theme_classic()


# ----Cantidad de reservas por temporada----

monthly <- hotel_data_w %>% 
  count(arrival_date_month, name = "reservas") %>% 
  arrange(match(arrival_date_month, month_levels))

cuts <- quantile(monthly$reservas, probs = c(1/3, 2/3), na.rm = TRUE)

monthly %>% 
  mutate(temporada = case_when(
    reservas <= cuts[1] ~ "Baja",
    reservas <= cuts[2] ~ "Media",
    TRUE ~ "Alta"
  )) %>% 
  ggplot(aes(x = arrival_date_month, y = reservas, fill = temporada)) +
  geom_col() +
  labs(title = "Reservas por mes y clasificación de temporada",
       x = "Mes de llegada", y = "Reservas") +
  theme_classic()


# ----Duracion promedio de estancias por hotel----

hotel_data_w <- hotel_data_w %>% 
  mutate(
    total_nights = coalesce(stays_in_week_nights, 0) + 
      coalesce(stays_in_weekend_nights, 0)
  )

hotel_data_w %>% 
  group_by(hotel) %>% 
  summarise(promedio_noches = mean(total_nights, na.rm = TRUE)) %>% 
  ggplot(aes(x = hotel, y = promedio_noches, fill = hotel)) +
  geom_col(width = 0.6) +
  labs(title = "Duración promedio de estancia por tipo de hotel",
       x = "Tipo de hotel",
       y = "Noches (promedio)") +
  theme_classic() +
  theme(legend.position = "none")


# ----Cantidad de reservas con niños y/o bebes----

summary(hotel_data_w$children)

hotel_data_w <- hotel_data_w %>% 
  mutate(
    kids_flag = (coalesce(children, 0) + coalesce(babies, 0)) > 0
  )

hotel_data_w %>% 
  mutate(grupo = if_else(kids_flag, "Con niños/bebés", "Solo adultos")) %>% 
  count(grupo, name = "cantidad_reservas") %>% 
  ggplot(aes(x = grupo, y = cantidad_reservas, fill = grupo)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = cantidad_reservas),
            vjust = -0.4,               
            size = 5,                  
            fontface = "bold") +         
  labs(title = "Reservas con niños y/o bebés",
       x = "",
       y = "Número de reservas") +
  theme_classic() +
  theme(legend.position = "none")


# ----Distribucion de reservas segun cantidad de estacionamientos requeridos----

hotel_data_w <- hotel_data_w %>% 
  mutate(
    canceled_flag = as.character(is_canceled) == "Si"
  )

hotel_data_w %>% 
  group_by(required_car_parking_spaces) %>% 
  summarise(n = n()) %>% 
  ggplot(aes(x = required_car_parking_spaces, y = n)) +
  geom_col() +
  labs(
    title = "Distribucion de estacionamientos requeridos",
    x = "Espacios requeridos",
    y = "Cantidad"
  ) +
  theme_classic()

# ----Distribucion de cancelación de reservas segun mes----

hotel_data_w %>% 
  group_by(arrival_date_month) %>% 
  summarise(cancelaciones = sum(canceled_flag, na.rm = TRUE)) %>% 
  ggplot(aes(x = arrival_date_month, y = cancelaciones)) +
  geom_col() +
  labs(title = "Cancelaciones por mes de llegada",
       x = "Mes", y = "Cancelaciones") +
  theme_classic()


# ------Pregunta de Equipo: ¿Los huéspedes repetidos cancelan menos?

hotel_data_w %>% 
  mutate(repetido = as.character(is_repeated_guest)) %>% 
  group_by(repetido) %>% 
  summarise(tasa_cancel = mean(canceled_flag, na.rm = TRUE),
            n = n()) %>% 
  ggplot(aes(x = repetido, y = tasa_cancel, fill = repetido)) +
  geom_col() +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Tasa de cancelación: huésped repetido vs. nuevo",
       x = "¿Huésped repetido?", y = "Tasa de cancelación") +
  theme_classic() +
  theme(legend.position = "none")


str(hotel_data_w)

hotel_data_w %>% 
  select(-c(total_nights, kids_flag, canceled_flag, month_date)) %>% 
  write.csv(file = "./cleaned_hotel_data.csv", quote = FALSE, row.names = FALSE)
