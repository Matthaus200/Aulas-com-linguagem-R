#Engenharia de Software 2BN
#Matthäus de Paula

#1)
carga <- read.table("Carga_no_ponto_de_falha.txt", header = TRUE)
t.test(carga$Carga, mu = 10, 
       alternative = "greater", 
       conf.level = 0.95)

#a carga média é maior que 10MPa.

#2)
library(readxl)
catalisadores <- read_excel("catalisadores.xlsx")
catalisadores$catalisador_1 <- as.numeric(gsub(",", ".", trimws(catalisadores$catalisador_1)))
catalisadores$catalisador_2 <- as.numeric(gsub(",", ".", trimws(catalisadores$catalisador_2)))

catalisadores <- na.omit(catalisadores)

str(catalisadores)

t.test(catalisadores$catalisador_1, catalisadores$catalisador_2,
       var.equal = TRUE,
       alternative = "two.sided",
       conf.level = 0.95)

#3)
s1 <- 5.1; n1 <- 11
s2 <- 4.7; n2 <- 16

Fcalc <- (s1^2) / (s2^2)
Fcalc

p_value <- 2 * min(pf(Fcalc, n1 - 1, n2 - 1), 1 - pf(Fcalc, n1 - 1, n2 - 1))
p_value

alpha <- 0.10
IC_inf <- Fcalc / qf(1 - alpha/2, n1 - 1, n2 - 1)
IC_sup <- Fcalc / qf(alpha/2, n1 - 1, n2 - 1)
c(IC_inf, IC_sup)

#4)
shapiro.test(carga$Carga)
qqnorm(carga$Carga)
qqline(carga$Carga)

#5)
shapiro.test(catalisadores$catalisador_1)
qqnorm(catalisadores$catalisador_1); qqline(catalisadores$catalisador_1)

shapiro.test(catalisadores$catalisador_2)
qqnorm(catalisadores$catalisador_2); qqline(catalisadores$catalisador_2)
