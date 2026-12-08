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

anova(modelo_inicial, modelo_campaña)                                 
tidy(modelo_campaña, conf.int = TRUE) |>
  mutate(efecto_pct = (exp(estimate) - 1) * 100)   
glance(modelo_campaña)                                     
coeftest(modelo_campaña, vcov = vcovHC(modelo_campaña, type = "HC3")) 

vif(modelo_campaña)                                        
bptest(modelo_campaña)                                     
par(mfrow = c(2, 2)) 
plot(modelo_campaña)                 
which(cooks.distance(modelo_campaña) > 4 / nrow(ventas_efectivas)) |> length()   
crPlots(modelo_campaña, terms = ~ descuento_pct)


pedidos_resueltos <- filter(df, estado_pedido %in% c("Entregado", "Cancelado", "Devuelto"))

g1 <- glm(problema ~ campana + categoria + canal_venta + segmento_cliente + descuento_pct,
          data = pedidos_resueltos, family = binomial)
g0 <- update(g1, . ~ . - campana)

anova(g0, g1, test = "Chisq")                  
tidy(g1, conf.int = TRUE, exponentiate = TRUE) 
vif(g1)
auc(roc(pedidos_resueltos$problema, fitted(g1)))       
1 - logLik(g1) / logLik(update(g1, . ~ 1))     
