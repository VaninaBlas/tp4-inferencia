setwd("C:/Users/vcondorpocco/Desktop/TP4")
datos_historicos = read.csv("datos_historicos.csv")$play.delay
datos_nueva_version = read.csv("datos_nueva_version.csv")$play.delay
datos_historicos

#Ejercicio 1
#(1a) 
media=mean(datos_historicos)
media
varianza=var(datos_historicos)
varianza
#(1b)
hist(datos_historicos, probability = TRUE, main="Histograma de datos historicos", freq = FALSE)
curve(dnorm(x,media,sqrt(varianza)), add=TRUE)
#Los datos parecen distribuirse de forma normal

#Ejercicio 2
#(2a)
u0=mean(datos_historicos)
u=mean(datos_nueva_version)
u

#Ejercicio 3
#(3a)
#H0=la actualizacion no aumenta el play-delay promedio
#H1=la actualizacion aumenta el play-delay promedio

#H0:u = u0 
#H1:u > u0

#(3b)
#R={T>1.645}



#Ejercicio 4
#(4a)
t=(u-u0)/sqrt(varianza/200)
t
#como t=1.570741 y t no es mayor que 1.645, no rechazo H0 entonces
#no envio el codigo a revisar

#(4b)
#R={T>2.33}

#4c y 4d grilla de bruno

#Ejercicio 5
#(5a)
set.seed(26)
datos_simulados=rnorm(200,u0,sqrt(varianza))
t_simulado=(mean(datos_simulados)-u0)/sqrt(varianza/200) 
#R={T>1.64}
t_simulado
#como t=-0.614167, no rechazo h0
#como supuse que h0 es verdadera es correcto no rechazar h0

#(5b)
set.seed(26)
t_10000=rep(0,10000)
for(i in 1:10000){
  datos_simulados=rnorm(200, u0,sqrt(varianza))
  t_simulado=(mean(datos_simulados)-u0)/sqrt(varianza/200)
  t_10000[i]=t_simulado
}
correctas = sum(t_10000 <= 1.645)
correctas
porcentaje_correctas=correctas/10000*100 
porcentaje_correctas


#Ejercicio 6
#(6a)
p_valor=1-pnorm(t)
p_valor
#Ejericio 7
#(7a)
#H0:p_valor = a
#H1:p_valor < a

#(7b)
#datos historicos

shapiro.test(datos_nueva_version)
shapiro.test(datos_historicos)



