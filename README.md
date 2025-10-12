1ACC0216 – TB1 – EDA: Hotel Booking Demand
## 🎯 Objetivo del trabajo
Realizar un análisis exploratorio de datos (EDA) para identificar patrones de comportamiento, generar visualizaciones, preparar los datos (valores faltantes y outliers) y extraer conclusiones iniciales usando R/RStudio. 


## 👥 Alumnos participantes
-Alexander Miranda Vivanco – U202315585
-Rafael Francisco Obregón Roca – U20221C340
-Gustavo Antonio Perez Rojas – U202421876
-Jose Alberto Quispe Zavaleta – U20221C464 

## 🗂️ Breve descripción del dataset
Nombre: Hotel booking demand
Origen base: versión original publicada por investigadores del ISCTE-IUL (Lisboa, Portugal), usualmente difundida vía repositorios públicos; para esta evaluación se modificó incorporando ruido: valores faltantes (NA) y outliers.
Cobertura: reservas de dos hoteles (urbano y resort), con variables como fecha de llegada, duración de la estancia, estacionamientos solicitados, número de adultos/niños/bebés, cancelaciones, canal de distribución, segmento de mercado y más. 

## 📊 Conclusiones

Preferencia por tipo de hotel: mayor volumen de reservas en City Hotel frente a Resort Hotel.
Temporalidad: la demanda aumenta de enero a julio y desciende de agosto a diciembre; en el agregado crece con los años.
Duración de estancia: promedio cercano a 4 noches en Resort y 3 noches en City.
Composición de reservas: predominan adultos sin niños/bebés.
Estacionamientos: baja solicitud de espacios de parking (no es prioritario ampliarlo).
Cancelaciones: más frecuentes en julio–agosto (y también mayo–junio).
Huésped repetido: los clientes recurrentes cancelan menos que los nuevos. 

## 📄 Licencia
Este repositorio se distribuye bajo la Licencia MIT (código y scripts).
Incluye una nota de atribución académica al curso 1ACC0216 – Fundamentos de Data Science (UPC) y a los autores del dataset original citados en la bibliografía del informe.

## 🔗 Repositorio / Entregables
data/: dataset original del curso y dataset final limpio.
code/: scripts en R para carga, inspección, preprocesamiento y visualización.
README.md: este documento.
