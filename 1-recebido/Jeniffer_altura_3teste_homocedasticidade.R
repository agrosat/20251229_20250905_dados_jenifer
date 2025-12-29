##Script de análise splitplot####

##Chamar Dados####
dados <- campo_1

attach(dados)
dados
print(dados)

## ANÁLISE DESCRITIVA ##

summary(altura)   ## resumo descritivo geral ##
sd(altura)        ## desvio padrão geral ##
var(altura)        ## variância geral ##

(sd(altura)/mean(altura))*100 ##coeficiente de variação##

boxplot(altura ~ factorA, xlab = "Cobertura", ylab = "altura")

boxplot(altura ~ factorB, xlab = "Tratamento", ylab = "altura")

boxplot(altura ~ bloco, xlab = "Bloco", ylab = "altura")

hist(altura)





###TESTE HOMOCEDASTICIDADE - HARTLEY####

library(agricolae)


# Criar o fator de tratamentos
trat <- interaction(dados$factorA, dados$factorB)

# Aplicar o teste

hartley.test(altura ~ trat, dados, size = "mean")

# Teste de Bartlett usando fórmula


bartlett.test(altura ~ trat, data = dados)


## Teste de levene ##
library(car)


# Criar fator de interação se for parcelas subdivididas
trat <- interaction(dados$factorA, dados$factorB)

# Teste de Levene (usando mediana)
resultado <- leveneTest(dados$altura ~ trat, center = median)
resultado




# Sintaxe básica usando fórmula
leveneTest(altura ~ trat, data = dados)


### TESTE DE NORMALIDADE - SHAPIRO-WILK###

shapiro.test(altura)


###ANOVA E TESTE DE TUKEY ####

dados <- campo_1

require(ExpDes)
split2.rbd (factorA, factorB, bloco, altura, quali = c(TRUE, TRUE), mcomp = "tukey", fac.names = c("cobertura", "tratamento"), sigT = 0.05, sigF = 0.05)

###TESTE DUNETT###

dunnett_split(factorA, factorB, bloco, altura, 0.05, "principal", 2.63)

dunnett_split(factorA, factorB, bloco, altura, 0.05, "secundario", 2.43)



##TRANSFORMAÇÃO DE DADOS###

##Tranformação de dados###

altura_norm<-log(altura)
altura_norm


####ANALISE DEPOIS DA TRANSFORMAÇÂO####

## ANÁLISE DESCRITIVA ##

summary(altura_norm)   ## resumo descritivo geral ##
sd(altura_norm)        ## desvio padrão geral ##
var(altura_norm)        ## variância geral ##

(sd(altura_norm)/mean(altura_norm))*100 ##coeficiente de variação##

boxplot(altura_norm ~ factorA, xlab = "Cobertura", ylab = "altura_norm")

boxplot(altura_norm ~ factorB, xlab = "Tratamento", ylab = "altura_norm")

boxplot(altura_norm ~ bloco, xlab = "Bloco", ylab = "altura_norm")

hist(altura_norm)





###TESTE HOMOCEDASTICIDADE - HARTLEY####

library(agricolae)


# Criar o fator de tratamentos
trat <- interaction(dados$factorA, dados$factorB)

# Aplicar o teste

hartley.test(altura_norm ~ trat, dados, size = "mean")

# Teste de Bartlett usando fórmula


bartlett.test(altura_norm ~ trat, data = dados)


## Teste de levene ##
library(car)


# Criar fator de interação se for parcelas subdivididas
trat <- interaction(dados$factorA, dados$factorB)

# Teste de Levene (usando mediana)
resultado <- leveneTest(dados$altura_norm ~ trat, center = median)
resultado




# Sintaxe básica usando fórmula
leveneTest(altura_norm ~ trat, data = dados)


### TESTE DE NORMALIDADE - SHAPIRO-WILK###

shapiro.test(altura_norm)


###ANOVA E TESTE DE TUKEY ####

dados <- campo_1


require(ExpDes)
split2.rbd (factorA, factorB, bloco, altura_norm, quali = c(TRUE, TRUE), mcomp = "tukey", fac.names = c("cobertura", "tratamento"), sigT = 0.05, sigF = 0.05)


###TESTE DUNETT###

dunnett_split(factorA, factorB, bloco, altura_norm, 0.05, "principal", 2.63)

dunnett_split(factorA, factorB, bloco, altura_norm, 0.05, "secundario", 2.43)
