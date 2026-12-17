##TP 4: Test de hipÓtesis para el play-delay de Netflix

#Grupo 26: Vanina COndorpocco, Matías Delorenzini, Bruno Gutierrez Estrin
datos_historicos = read.csv("datos_historicos.csv")$play.delay
datos_nueva_version = read.csv("datos_nueva_version.csv")$play.delay

# 1 - Validación visual de los datos históricos

#1a)
mean(datos_historicos)
sd(datos_historicos)
var(datos_historicos)

#RTA: La media de los datos históricos de "play-delay" es de 42,17073. 
#La varianza muestral de los datos históricos de "play-delay" es de (7.371779)^2,
#es decir, 54.34312.

#1b)
hist(datos_historicos, freq=FALSE, main="Histograma de datos históricos",xlab="play-delay",ylab="densidad")
curve(dnorm(x, mean(datos_historicos), sd(datos_historicos)), add=TRUE)
#RTA: A ojímetro, los datos parecerían corresponder a los de una normal.

# 2 - Grupo de prueba (nueva versión)

#2a)
mean(datos_nueva_version)

#RTA: Usando los datos de los 200 nuevos usuarios,la esperanza del “play-delay”
#de la actualización es 42.9895.

# 3 - Construcción del test de hipótesis

#3a)
#RTA: Para mantener acotada la probabilidad de decidir que la actualización
#aumenta el “play-delay” cuando en realidad esto no es así, definimos la 
#hipótesis nula como "La media del play-delay de la nueva versión es
#igual a la media del play delay con la versión histórica" y a la hipótesis
#alternativa como "La media del play-delay de la nueva versión es mayor a la
#media del play-delay histórica". De esta forma, la probabilidad de error de
#tipo 1 (rechazar H0 cuando H0 es verdadera) puede expresarse como la proba
#de rechazar que la media del play-delay de la nueva versión sea menor o
#igual a la media del play delay con la versión histórica cuando esto no es así;
#en otras palabras, es la proba de decidir que la actualización aumenta el 
#play-delay cuando en realidad esto no es así.

#3b)

#RTA: Para este test se propone utilizar como estadístico al promedio
#estandarizado de X. En el punto 2 se planteó la asunción de que X seguía una
#distribución normal con media mu (el parámetro buscado) y misma varianza que
# la de los datos históricos (54.34312). El promedio de X sigue así una
#distribución normal con media mu y la varianza de X sobre n=200. Sabemos así
#que, bajo hipótesis nula, el estadístico propuesto sigue una distribución
#normal con media cero y varianza 1.
#     Luego, para definir la región de rechazo queremos que el estadístico T sea
#mayor a un valor "q" que cumpla que la probabilidad de error tipo 1 sea 0,05.
#En la presentación se justifica cómo se obtiene que q es el cuantil a derecha 
#0,05 de T, que sigue una distribución normal con media cero y varianza 1. es
#decir, q=1,645.

# 4 - Toma de Decisiones

#4a) 
tobs<- (mean(datos_nueva_version) - mean(datos_historicos))/sqrt(var(datos_historicos)/200)
#RTA: Basándose en las nuevas observaciones, se percibe un Tobs=1.570741, el
#cual no pertenece a la región de rechazo en tanto es inferior a 1,645. Luego,
# no se tiene evidencia significativa a nivel 5% para rechazar que la media del
#play-delay de la nueva versión sea igual que la histórica. Así, no se manda a 
# auditar el código

#4b)
#Para un nivel de significancia de 0,01, la región de rechazo debe ser tal que 
# la proba de EI sea igual a 0,01. Por la misma lógica que en el inciso 3b (ver
#presentación), q es el cuantil a derecha 0,01 = 2,33.

#Para un alfa prima menor que alfa, la región de rechazo es menor porque se 
#necesita un valor de T más grande para rechazar Hipótesis Nula. Luego, se da
#menos seguido el envío a revisión del código.

#Para un alfa prima mayor que alfa, la región de rechazo es mayor porque se 
#necesita un valor de T más pequeño para rechazar Hipótesis Nula. Luego, se da
#menos seguido el envío a revisión del código.


#4c)
alfa<-seq(from=0.01, to=0.1, by=0.01)

buscador_de_pvalor <-function(alfa, tobs){
  res<-numeric(length(alfa))
  for(i in 1:length(alfa)){
    if(tobs > qnorm(alfa[i],lower.tail=FALSE)){
      res[i]=FALSE
    }else{
      res[i]=TRUE
    }
  } 
  for(j in 1:length(alfa)-1){
    if(res[j]==1 && res[j+1]==0){
      return(alfa[j])  ##función devuelve último valor para el que no se rechaza H0
    }
  }
  return(alfa[length(alfa)])
}

buscador_de_pvalor(alfa,tobs)
#RTA: El valor más grande de los pertenecientes al vector alfa para el cual no se 
#rechaza la hipótesis nula con los datos observados es 0,05. El valor más chico
#a dos decimales para el cual se rechaza la hipótesis nula es 0,06.

#4d)
tercer_digito<-seq(from=0.05,to=0.06,by=0.001)
buscador_de_pvalor(tercer_digito,tobs)
#RTA: El valor más grande tomando tres decimales para el cual no se 
#rechaza la hipótesis nula con los datos observados es 0,058.El valor más grande
#a tres decimales para el cual se rechaza la hipótesis nula es 0,059.



# 5 - Significancia y Error Tipo I

#5a)
set.seed(26)
media_historica<-mean(datos_historicos)
sd_historica<-sd(datos_historicos)
muestra_ej5<-rnorm(n=200,media_historica,sd_historica)

tobs_ej5<-(mean(muestra_ej5) - mean(datos_historicos))/sqrt(var(datos_historicos)/200)
#RTA: Se observa un Tobs = -0.6175914. Dada una región de rechazo de T mayor a q
#tal que q cumpla que la probabilidad de error tipo I sea igual a 0,05, es decir,
#que la proba de que T sea mayor a q dado que el play-delay de la nueva versión
# es igual al original (H0 verdadera). Necesitamos (demostración en presentación)
# así que q sea el cuantil a derecha de 0,05: q es 1,645. Como el nuevo Tobs de
# este ejercicio 5 es menor a 1,645, no hay evidencia significativa para 
#rechazar a nivel 5%  que la media del play-delay de la nueva versión sea igual 
#que la media histórica. Así, no se manda a revisar el código.

#5b)
simulaciones_con_distribución_histórica<-function(R, media_historica, datos_historicos){
  res<-numeric(R)
  for(i in 1:R){
    datos_simulados<-rnorm(n=200,media_historica,sd_historica)
    if( (mean(datos_simulados) - media_historica)/sqrt(var(datos_historicos)/200)>= 1.645){
      res[i]=FALSE
    }else{
      res[i]=TRUE
    }
  }
  return(res)
}

cant_decisiones_correctas<-sum(simulaciones_con_distribución_histórica(10000,media_historica,datos_historicos))/10000

#RTA: En las simulaciones, se tomó la decisión correcta el 95,11% de la veces.
#POr el nivel dado, se esperaba que este valor estuviera en torno al 95%.

# 6 - Dos formas de ver el p-valor

#6a)

pvalor <- 1-pnorm(tobs)

#RTA: Demostrado en la presentación, el p-valor es la proba de que T sea mayor
#a 1,645 bajo hipótesis nula. Luego, T tiene distribución normal de media 0 y
#varianza 1, por lo que el p-valor es 0.05812141.

#6b)

#RTA: Este valor obtenido es el mismo que se obtuvo en el ejercicio 4d: mientras
#realizado en el ítem 4 es una estimación del p-valor, el obtenido "por tabla"
#o por R es el teórico.

# 7 - ¿Cómo sé que los datos son normales?
  
#7a)

#RTA: Específicamente en este contexto, para testear la normalidad de los datos
#de la versión histórica como los de la nueva vía Test Shapiro-Wilk, correspondería
#plantear la hipótesis nula como "El p-valor es igual a alfa",
#respectivamente. La hipotesis alternativa sería en ambos casos que "El pvalor es mayor a alfa".

#7b)

shapiro.test(datos_nueva_version)
shapiro.test(datos_historicos)


#RTA: Se observa un p-valor de los datos de la nueva versión de 0,867 y un
#p-valor en el caso de los datos históricos de 0,7617. Como ambos valores son 
#(ampliamente) mayores que el alfa propuesto de 0,05, no hay evidencia a
#nivel 5% para rechazar la hipótesis de que los datos provengan de una distribución
#normal en ninguno de los dos casos. Por convención, esto es suficiente para 
#afirmar que los datos provienen de una normal.


