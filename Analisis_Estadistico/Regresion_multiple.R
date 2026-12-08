library(tidyverse) 
library(broom) 
library(car)
library(lmtest)
library(sandwich) 
library(pROC)

librerias <- c("tidyverse", "broom", "car", "lmtest", "sandwich", "pROC")

install.packages(librerias, repos = "https://cloud.r-project.org")

df <- read_csv("datos_limpios_ventas.csv") |>
  mutate(campana = relevel(factor(campana), ref = "Sin campaña"),
         across(c(categoria, canal_venta, segmento_cliente), factor),
         problema = as.integer(estado_pedido %in% c("Cancelado", "Devuelto")))

ventas_efectivas <- filter(df, problema == 0) 

modelo_inicial <- lm(log(venta_neta_clp) ~ categoria + canal_venta + segmento_cliente + descuento_pct ,
                     data = ventas_efectivas) #modelo sin tener en cuenta si hubo o no campaña en esa venta

modelo_campaña <- update(modelo_inicial, . ~ . + campana) #se actualiza el modelo inicial ahora teniendo en cuenta la presencia de alguna campaña