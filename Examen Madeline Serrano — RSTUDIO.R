#Eliminaremos faltantes de las columnas rating, year, acidity y body
colSums(is.na(Wines[, c("year", "acidity", "body", "rating")]))
#Notamos que existen 2 N.V. en la columna de year, estos pueden ser identidicados como valores string para R studio 
#Vamos a convertir estos valores a numericos para no tener datos que puedan perjudicar nuestra regresión como lo pide el ejercicio
Wines$year <- as.numeric(Wines$year)
Wines$acidity <- as.numeric(Wines$acidity)
Wines$body <- as.numeric(Wines$body)
Wines$rating <- as.numeric(Wines$rating)
#Creamos la columna llamada vardep
Wines$vardep <- ifelse(Wines$rating>4.2,1,0)
sum(Wines$vardep)
nrow(Wines)
mean(Wines$vardep==1)*100
#un 24% de los vinos tiene puntuación mayor a 4.2 
#realizamos regresión logística con la variable dependiente Vardep
Regression <- glm(vardep~year+acidity+body,data = Wines,family = binomial)
summary(Regression)
coef(summary(Regression))[,"Pr(>|z|)"]
##Podemos observar que las varibles mas significativas son el cuerpo y el año del vino
##Segunda predicción de la Regresión anterior
new_log <- data.frame(year=1990, acidity= 3, body=3)
predict(Regression, newdata = new_log, type = "response")
#tiene un 53.97% de probabilidad de que supere un rating de 4.2
##Matriz de confusión
p <- predict(Regression, type= "response")
pred_clas <- ifelse(p>=0.5,1,0)
table(Actual= factor(pred_clas, levels = c(0,1)))
#Metrica de exactitud de la matriz de confusión 
mean(pred_clas== Wines$vardep)
##árbol de decisión, matriz de confusión y métrica de exactitud
#Podemos observar que la matriz de confusión nos devolvió 0 verdaderos positivos y 1 solo falso positivo, mientras que muestra 5913 falsos negativos y 157 verdaderos negativos. Lo que quiere decir que el modelo, no está acertando correctamente en la probabilidad de que el evento ocurra. 
library(rpart)
library(rpart.plot)
arbol <- rpart(factor(vardep) ~ year + acidity + body, data= Wines, method= "class")
pred_tree <- predict(arbol, type= "class")
mc_tree <- table(
  Actual= factor(Wines$vardep,levels=c(0,1)), Pred= factor(pred_tree,levels=c(0,1))
                 )
mc_tree
##Accurancy
accurancy_tree <- mean(as.integer(as.character(pred_tree))== Wines$vardep)
accurancy_tree
arbol$variable.importance
rpart.plot(arbol)
#####Nueva probabilidad 
new_tree <- data.frame(year=1990, acidity= 3, body=3)
probs <- predict(arbol, newdata= new_tree, type= "prob")
prob_1990 <- probs[1, "1"]
prob_1990

