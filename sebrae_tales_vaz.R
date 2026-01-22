### LEITURA BANCOS ###
library(readr)
library(tidyverse)
dados_analise <- read_delim("microdados_ed_basica_2024.csv", 
                                        delim = ";", escape_double = FALSE, locale = locale(encoding = "Latin1"), 
                                        trim_ws = TRUE)


### ELIMINANDO ESCOLAS QUE NAO SE ADEQUAM ###
dados_eliminatorios<-select(dados_analise, CO_ENTIDADE, SG_UF, TP_LOCALIZACAO, TP_DEPENDENCIA, TP_SITUACAO_FUNCIONAMENTO, IN_FUND)
dados_eliminatorios<-filter(dados_eliminatorios, SG_UF == "BA")
dados_eliminatorios<-filter(dados_eliminatorios, TP_LOCALIZACAO == 2)
dados_eliminatorios<-filter(dados_eliminatorios, TP_DEPENDENCIA == c(1,2,3))
dados_eliminatorios<-filter(dados_eliminatorios, TP_SITUACAO_FUNCIONAMENTO == 1)
dados_eliminatorios<-filter(dados_eliminatorios, IN_FUND == 1)


### VOLTANDO PRO MEU OBJETO ORIGINAL ###
dados_analise<-left_join(dados_eliminatorios, dados_analise, by = "CO_ENTIDADE")


### BANCO DE DADOS VARIAVEIS SOCIODEMOGRAFICAS ###
dados_sociodemog<-select(dados_analise, NO_UF, CO_ENTIDADE, NO_MUNICIPIO, NO_MESORREGIAO, NO_MICRORREGIAO, 
                        NO_DISTRITO, NO_ENTIDADE, TP_LOCALIZACAO_DIFERENCIADA, IN_FUND_AI, IN_FUND_AF)



### TRATAMENTO DE DADOS DO BANCO SOCIODEMOGRAFICO ###
dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA[dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA == 0] <- "Localização não diferenciada"
dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA[dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA == 1] <- "Área de assentamento"
dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA[dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA == 2] <- "Terra indígena"
dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA[dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA == 3] <- "Comunidade quilombola"
dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA[dados_sociodemog$TP_LOCALIZACAO_DIFERENCIADA == 8] <- "Área de povos e comunidades tradicionais"

dados_sociodemog$IN_FUND_AI[dados_sociodemog$IN_FUND_AI== 0] <- "Não"
dados_sociodemog$IN_FUND_AI[dados_sociodemog$IN_FUND_AI== 1] <- "Sim"

dados_sociodemog$IN_FUND_AF[dados_sociodemog$IN_FUND_AF== 0] <- "Não"
dados_sociodemog$IN_FUND_AF[dados_sociodemog$IN_FUND_AF== 1] <- "Sim"


### BANCO DE DADOS VARIAVEIS DA ESTRUTURA ESCOLAR ###
dados_estrutura<-select(dados_analise, CO_ENTIDADE, IN_AGUA_POTAVEL, IN_ENERGIA_INEXISTENTE, IN_ESGOTO_INEXISTENTE, 
                        IN_TRATAMENTO_LIXO_INEXISTENTE, IN_BANHEIRO)


### TRATAMENTO DE DADOS DO BANCO ESTRUTURA ESCOLAR ###
colnames(dados_estrutura) <- c("CO_ENTIDADE", "IN_AGUA_POTAVEL", "ENERGIA", "ESGOTO", 
                               "LIXO", "IN_BANHEIRO")
dados_estrutura$ENERGIA[dados_estrutura$ENERGIA== 1] <- 0
dados_estrutura$ENERGIA[dados_estrutura$ENERGIA== 0] <- 1

dados_estrutura$ESGOTO[dados_estrutura$ESGOTO== 1] <- 0
dados_estrutura$ESGOTO[dados_estrutura$ESGOTO== 0] <- 1

dados_estrutura$LIXO[dados_estrutura$LIXO== 1] <- 0
dados_estrutura$LIXO[dados_estrutura$LIXO== 0] <- 1
dados_estrutura$LIXO[dados_estrutura$LIXO== 9] <- 0.5



### BANCO DE DADOS VARIAVEIS DO FOMENTO A ATIVIDADES EAD ###
dados_fomentadores<-select(dados_analise, CO_ENTIDADE, IN_LABORATORIO_INFORMATICA, IN_DESKTOP_ALUNO, IN_COMP_PORTATIL_ALUNO,
                        IN_TABLET_ALUNO, IN_INTERNET, IN_INTERNET_ALUNOS, IN_INTERNET_APRENDIZAGEM, 
                        IN_ACESSO_INTERNET_COMPUTADOR, IN_ACES_INTERNET_DISP_PESSOAIS, IN_EAD, IN_BANDA_LARGA, 
                        TP_ATIVIDADE_COMPLEMENTAR)


### TRATAMENTO DE DADOS DO BANCO FOMENTO ###
dados_fomentadores$IN_ACESSO_INTERNET_COMPUTADOR[dados_fomentadores$IN_ACESSO_INTERNET_COMPUTADOR== 9] <- 0.5
dados_fomentadores$IN_ACES_INTERNET_DISP_PESSOAIS[dados_fomentadores$IN_ACES_INTERNET_DISP_PESSOAIS== 9] <- 0.5


### BANCO DE DADOS DE VARIAVEIS QUANTITATIVAS ###
dados_quantitativo<-select(dados_analise, CO_ENTIDADE, QT_SALAS_UTILIZADAS, QT_DESKTOP_ALUNO, QT_COMP_PORTATIL_ALUNO,
                        QT_TABLET_ALUNO, QT_MAT_FUND, QT_DOC_FUND, QT_TUR_FUND)


### TROCANDO VALORES NAs POR 0
dados_estrutura <- dados_estrutura %>% mutate_if(is.numeric, ~replace_na(., 0))
dados_fomentadores <- dados_fomentadores %>% mutate_if(is.numeric, ~replace_na(., 0))
dados_quantitativo <- dados_quantitativo %>% mutate_if(is.numeric, ~replace_na(., 0))


### CRIACAO DO INDICE DE 0 A 1 PARA O BANCO DE ESTRUTURA ESCOLAR E FOMENTADORES ###
dados_estrutura$MEDIA_ESTRUTURA <- rowMeans(dados_estrutura[, 2:6])
dados_fomentadores$MEDIA_FOMENTADORES <- rowMeans(dados_fomentadores[, 2:13])


### CRIAÇÃO DO ÍNDICE DE 0 A 1 NORMALIZADO E LEVANDO EM CONTA OS FATORES DO BANCO DE DADOS DE VARIAVEIS QUANTITATIVAS ###
variaveis <- c(
  "QT_SALAS_UTILIZADAS",
  "QT_DESKTOP_ALUNO",
  "QT_COMP_PORTATIL_ALUNO",
  "QT_TABLET_ALUNO",
  "QT_MAT_FUND",
  "QT_DOC_FUND",
  "QT_TUR_FUND"
)


normalizar <- function(x) {
  (x - min(x)) / (max(x) - min(x))
}

dados_quantitativo_norm <- dados_quantitativo[, c("CO_ENTIDADE", variaveis)]
dados_quantitativo_norm[variaveis] <- lapply(dados_quantitativo_norm[variaveis], normalizar)

dados_quantitativo_norm$MEDIA_QUANTITATIVO <- rowMeans(dados_quantitativo_norm[variaveis])
dados_quantitativo<-left_join(dados_quantitativo, dados_quantitativo_norm, by = "CO_ENTIDADE")


### JUNTANDO OS TODOS OS DADOS ANALISADOS ###
dados_analise<-dados_quantitativo
dados_analise<-left_join(dados_analise, dados_estrutura, by = "CO_ENTIDADE")
dados_analise<-left_join(dados_analise, dados_sociodemog, by = "CO_ENTIDADE")
dados_analise<-left_join(dados_analise, dados_fomentadores, by = "CO_ENTIDADE")


### CRIACAO DO INDICE FINAL ###
dados_analise$INDICE <- rowMeans(
  dados_analise[, c("MEDIA_QUANTITATIVO", "MEDIA_ESTRUTURA", "MEDIA_FOMENTADORES")])

### SELECIONANDO APENAS AS ESCOLAS DO PERCENTIL 95 DO INDICE ###
p95 <- as.numeric(quantile(dados_analise$INDICE, 0.95))

escolas_aptas <-filter(dados_analise, INDICE >= p95)

dados_analise$apta <- ifelse(dados_analise$INDICE >= 0.5798888, "sim", "não")

### BAIXANDO O BANCO DE DADOS FINAL ###
write.csv(dados_analise, "dados_sebrae.csv")
write.csv(escolas_aptas, "dados_sebrae_escolas_aptas.csv")



