# Pacotes necessários
if(!require(openxlsx)) install.packages("openxlsx")
if(!require(tidyverse)) install.packages("tidyverse")

library(tidyverse)
library(openxlsx)


# 2) Pré-processamento: medidas por cor e Raça
base_new <- base %>%
  filter(Idade >= 18 & Idade <= 64)  

# 3) Estatísticas descritivas
tab1 <- base_new %>%
  group_by(Sexo, Cor, `Contribuinte Previdência`) %>%
  summarise(
    Observações = n(),
    Mediana = median(Renda, na.rm = TRUE),
    Média = mean(Renda, na.rm = TRUE),
    `Desvio Padrão` = sd(Renda, na.rm = TRUE),
    `Coeficiente de Variação` = (sd(Renda, na.rm = TRUE) / mean(Renda, na.rm = TRUE)) * 100,
  )  %>%
  arrange(Sexo, Cor, `Contribuinte Previdência`) 

wb <- createWorkbook()
addWorksheet(wb, "Resumo")
writeData(wb, "Resumo", tab1)

# opcional: ajustar largura das colunas
setColWidths(wb, sheet = "Resumo", cols = 1:ncol(tab1), widths = "auto")

saveWorkbook(wb, "Resumo_Estatistico_sexo.xlsx", overwrite = TRUE)

# 2) Pré-processamento: medidas por instrução
base_instrucao <- base_new %>%
  filter(Idade >= 18 & Idade <= 64)  #Idade ativa

# # Criar botão de download (se quiser)
# attach_excel <- base_instrucao %>%
#   download_this(
#     output_name = "Renda_PNAD_Instrucao",
#     output_extension = ".xlsx",
#     button_label = "⬇️ Baixar Excel",
#     button_type = "success"
#   )


# 3) Estatísticas descritivas
tab2 <- base_instrucao %>%
  group_by(Sexo, Cor, `Contribuinte Previdência`, Instrução) %>%
  summarise(
    Observações = n(),
    Mediana = median(Renda, na.rm = TRUE),
    Média = mean(Renda, na.rm = TRUE),
    `Desvio Padrão` = sd(Renda, na.rm = TRUE)
  ) %>%
  arrange(Sexo, Cor, `Contribuinte Previdência`, Instrução)

wb <- createWorkbook()
addWorksheet(wb, "Resumo")
writeData(wb, "Resumo", tab2)

# opcional: ajustar largura das colunas
setColWidths(wb, sheet = "Resumo", cols = 1:ncol(tab2), widths = "auto")

saveWorkbook(wb, "Resumo_Estatistico_cor.xlsx", overwrite = TRUE)


# 4) Comparação entre cor
tab3 <- base_new %>%
  select(Cor, Renda)%>%
  group_by(Cor)%>%
  summarise(
    `Renda Média` = mean(Renda, na.rm = TRUE)
  )%>%
  mutate(
    `Razão em relação à Branca` =  `Renda Média`[Cor == "Branca"]/`Renda Média`
  )

wb <- createWorkbook()
addWorksheet(wb, "Resumo")
writeData(wb, "Resumo", tab3)

# opcional: ajustar largura das colunas
setColWidths(wb, sheet = "Resumo", cols = 1:ncol(tab3), widths = "auto")

saveWorkbook(wb, "Resumo_Estatistico_razao_cor.xlsx", overwrite = TRUE)

# 5) Comparação da renda média dos homens em relação a cor
tab4 <- base_new %>%
  select(Cor, Sexo, Renda)%>%
  group_by(Cor, Sexo)%>%
  summarise(
    `Renda Média` = mean(Renda, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Sexo) %>%
  filter(Sexo == "Homem")%>%
  mutate(
    `Razão em relação à Branca` =  `Renda Média`[Cor == "Branca"]/`Renda Média`
  )

wb <- createWorkbook()
addWorksheet(wb, "Resumo")
writeData(wb, "Resumo", tab4)

# opcional: ajustar largura das colunas
setColWidths(wb, sheet = "Resumo", cols = 1:ncol(tab4), widths = "auto")

saveWorkbook(wb, "Resumo_Estatistico_razao_cor_homem.xlsx", overwrite = TRUE)

# 6) Comparação da renda média das mulheres em relação a cor
tab5 <- base_new %>%
  select(Cor, Sexo, Renda)%>%
  group_by(Cor, Sexo)%>%
  summarise(
    `Renda Média` = mean(Renda, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Sexo) %>%
  filter(Sexo == "Mulher")%>%
  mutate(
    `Razão em relação à Branca` =  `Renda Média`[Cor == "Branca"]/`Renda Média`
  )

wb <- createWorkbook()
addWorksheet(wb, "Resumo")
writeData(wb, "Resumo", tab5)

# opcional: ajustar largura das colunas
setColWidths(wb, sheet = "Resumo", cols = 1:ncol(tab5), widths = "auto")

saveWorkbook(wb, "Resumo_Estatistico_razao_cor_mulher.xlsx", overwrite = TRUE)

# 7) Comparação da renda média por sexo em relação a cor
tab6 <- base_new %>%
  select(Cor, Sexo, Renda) %>%
  group_by(Cor, Sexo) %>%
  summarise(
    `Renda Média` = mean(Renda, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(Cor) %>%
  mutate(
    `Razão Homem/Mulher` = `Renda Média`[Sexo == "Homem"] / `Renda Média`[Sexo == "Mulher"]
  ) %>%
  ungroup() %>%
  distinct(Cor, `Razão Homem/Mulher`)

wb <- createWorkbook()
addWorksheet(wb, "Resumo")
writeData(wb, "Resumo", tab6)

# opcional: ajustar largura das colunas
setColWidths(wb, sheet = "Resumo", cols = 1:ncol(tab6), widths = "auto")

saveWorkbook(wb, "Resumo_Estatistico_razao_sexo_cor.xlsx", overwrite = TRUE)
















