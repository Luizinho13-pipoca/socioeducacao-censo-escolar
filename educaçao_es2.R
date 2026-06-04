# =========================================================
# ANÁLISE DAS ESCOLAS COM FUNCIONAMENTO SOCIOEDUCATIVO - INEP 2025
# =========================================================
#
# Este script organiza o caminho analítico que fomos construindo ao longo
# das conversas para trabalhar com as bases do INEP de 2025.
#
# A ideia central foi partir da marcação institucional nativa do Censo Escolar
# (`IN_LOCAL_FUNC_SOCIOEDUCATIVO == 1`) e, a partir daí, testar sucessivos
# refinamentos para entender melhor que tipos de escola estavam sendo reunidos
# nesse universo.
#
# Ao longo do processo, percebemos que esse marcador institucional sozinho não
# delimita bem o que seria uma escola socioeducativa "típica". A base mistura:
#
# - unidades mais próximas do socioeducativo juvenil;
# - escolas com forte presença de EJA;
# - escolas regulares / híbridas;
# - casos residuais e pouco claros.
#
# Por isso, a tipologia final abaixo NÃO pretende ser exata. Ela é um recorte
# empírico defensável, construído a partir de testes sucessivos com variáveis
# nativas do INEP, buscando um equilíbrio entre coerência substantiva e
# viabilidade analítica.
#
# Também incorporamos ao script:
# - a junção com a base de escolas;
# - a criação de variáveis etárias e proporcionais;
# - a tipologia final;
# - a tipologia auxiliar por nome da escola (apenas para validação);
# - a limpeza da variável de profissionais de segurança;
# - e blocos finais de diagnóstico para avaliar a coerência do resultado.
#
# =========================================================
# 0. PACOTES
# =========================================================

library(tidyverse)
library(stringr)
library(scales)

# =========================================================
# 1. IMPORTAÇÃO DAS BASES
# =========================================================

# Base agregada de matrículas por escola
# Aqui ficam as contagens de matrículas por faixa etária, modalidade etc.
dados_2025 <- read.csv2("Tabela_Matricula_2025.csv")

# Base com características institucionais das escolas
# Aqui ficam nome da escola, UF, município, segurança, dependência etc.
escola_2025 <- read.csv2("Tabela_Escola_2025.csv")

# Conferência rápida dos nomes das variáveis
names(dados_2025)
names(escola_2025)

# =========================================================
# 2. IDENTIFICAÇÃO DAS ESCOLAS COM FUNCIONAMENTO SOCIOEDUCATIVO
# =========================================================

# Primeiro, observamos quantas escolas aparecem ou não com a marcação nativa
# de funcionamento em local socioeducativo.
escola_2025 %>% count(IN_LOCAL_FUNC_SOCIOEDUCATIVO)

# Mantemos apenas as escolas assinaladas como funcionando em local socioeducativo.
escola_se <- escola_2025 %>% 
  filter(IN_LOCAL_FUNC_SOCIOEDUCATIVO == 1)

# Quantidade de escolas distintas nesse recorte institucional.
escola_se %>% 
  summarise(total_escolas_se = n_distinct(CO_ENTIDADE))

# Vetor com os códigos das escolas para usar na filtragem da base de matrículas.
co_escolas_se <- escola_se %>% 
  pull(CO_ENTIDADE)

# =========================================================
# 3. FILTRAGEM DA BASE DE MATRÍCULAS
# =========================================================

# Aqui ficamos apenas com as matrículas das escolas identificadas no recorte
# socioeducativo institucional.
dados_se <- dados_2025 %>% 
  filter(CO_ENTIDADE %in% co_escolas_se)

# Conferimos quais escolas do recorte aparecem de fato na base de matrículas.
escolas_com_matricula <- dados_se %>% 
  distinct(CO_ENTIDADE)

# E identificamos se alguma escola da base institucional não apareceu na base
# agregada de matrículas.
escolas_sem_matricula <- escola_se %>% 
  filter(!CO_ENTIDADE %in% escolas_com_matricula$CO_ENTIDADE)

escolas_sem_matricula

# =========================================================
# 4. PRIMEIRA LEITURA: TOTAL BRUTO DE MATRÍCULAS
# =========================================================

# Este foi o ponto de partida mais amplo: olhar o total bruto de matrículas da
# educação básica dentro das escolas marcadas como socioeducativas.
#
# Rapidamente percebemos que essa medida ficava inflada, especialmente pela
# presença de EJA e por escolas que, embora marcadas como socioeducativas,
# pareciam ter outro perfil.
resumo_bruto <- dados_se %>% 
  summarise(total_matriculas = sum(QT_MAT_BAS, na.rm = TRUE))

resumo_bruto

# Distribuição básica do total de matrículas por escola.
dados_se %>% 
  summarise(
    min_matriculas   = min(QT_MAT_BAS, na.rm = TRUE),
    max_matriculas   = max(QT_MAT_BAS, na.rm = TRUE),
    media_matriculas = mean(QT_MAT_BAS, na.rm = TRUE)
  )

# Escolas com maior número de matrículas.
dados_se %>% 
  arrange(desc(QT_MAT_BAS)) %>% 
  select(CO_ENTIDADE, QT_MAT_BAS) %>% 
  head(10)

# =========================================================
# 5. SEGUNDA LEITURA: FOCO NO PÚBLICO JUVENIL (11 A 17 ANOS)
# =========================================================

# Como o total bruto não parecia refletir bem o universo socioeducativo juvenil,
# passamos a trabalhar com uma proxy mais próxima desse público: a soma das
# matrículas de 11 a 14 anos com as de 15 a 17 anos.

dados_se <- dados_se %>% 
  mutate(
    jovens = QT_MAT_BAS_11_14 + QT_MAT_BAS_15_17
  )

resumo_faixa_etaria <- dados_se %>% 
  summarise(
    mat_11_14   = sum(QT_MAT_BAS_11_14, na.rm = TRUE),
    mat_15_17   = sum(QT_MAT_BAS_15_17, na.rm = TRUE),
    total_11_17 = sum(jovens, na.rm = TRUE)
  )

resumo_faixa_etaria

# Distribuição dessa nova medida.
dados_se %>% 
  summarise(
    max_jovens   = max(jovens, na.rm = TRUE),
    media_jovens = mean(jovens, na.rm = TRUE)
  )

# Escolas com maior número absoluto de jovens.
dados_se %>% 
  arrange(desc(jovens)) %>% 
  select(CO_ENTIDADE, QT_MAT_BAS, jovens) %>% 
  head(10)

# =========================================================
# 6. TRAJETÓRIA INICIAL DO REFINAMENTO
# =========================================================

# Este bloco preserva uma etapa importante da análise: a passagem do total bruto
# para o foco em jovens e, depois, para um recorte baseado no predomínio juvenil.
#
# Embora a tipologia final tenha ficado mais sofisticada, vale manter esta etapa
# porque ela registra o desenvolvimento do raciocínio.

dados_se <- dados_se %>% 
  mutate(
    proporcao_jovens = if_else(QT_MAT_BAS > 0, jovens / QT_MAT_BAS, NA_real_)
  )

dados_se_puro <- dados_se %>% 
  filter(proporcao_jovens > 0.8)

resumo_refinado <- dados_se_puro %>% 
  summarise(
    total_jovens_refinado = sum(jovens, na.rm = TRUE),
    escolas_refinadas     = n()
  )

resumo_refinado

trajetoria <- tibble(
  etapa = c(
    "Matrículas totais\n(QT_MAT_BAS)",
    "Matrículas 11 a 17 anos",
    "Recorte refinado\n(proporção > 80%)"
  ),
  valor = c(
    sum(dados_se$QT_MAT_BAS, na.rm = TRUE),
    sum(dados_se$jovens, na.rm = TRUE),
    sum(dados_se_puro$jovens, na.rm = TRUE)
  )
)

ggplot(trajetoria, aes(x = etapa, y = valor)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = comma(valor, big.mark = ".")), vjust = -0.3, size = 5) +
  labs(
    title = "Refinamento das estimativas de matrículas em escolas socioeducativas",
    x = NULL,
    y = "Número de matrículas"
  ) +
  theme_minimal(base_size = 13)

ggplot(dados_se, aes(x = QT_MAT_BAS, y = jovens)) +
  geom_point(alpha = 0.7) +
  labs(
    title = "Comparação entre matrículas totais e matrículas de 11 a 17 anos",
    x = "Total de matrículas na escola",
    y = "Matrículas de 11 a 17 anos"
  ) +
  theme_minimal(base_size = 13)

# =========================================================
# 7. JUNÇÃO COM A BASE DE ESCOLAS
# =========================================================

# Neste ponto juntamos aos dados de matrícula algumas variáveis institucionais
# da base escola, que ajudam na interpretação posterior.
dados_se <- dados_se %>% 
  left_join(
    escola_se %>% 
      select(
        CO_ENTIDADE,
        NO_ENTIDADE,
        TP_LOCALIZACAO,
        SG_UF,
        NO_MUNICIPIO,
        TP_DEPENDENCIA,
        IN_PODER_PUBLICO_PARCERIA,
        IN_LOCAL_FUNC_UNID_PRISIONAL,
        QT_PROF_SEGURANCA,
        IN_REGULAR,
        IN_EJA,
        IN_PROFISSIONALIZANTE
      ),
    by = "CO_ENTIDADE"
  )

# =========================================================
# 8. LIMPEZA DE VARIÁVEIS E CRIAÇÃO DE MEDIDAS DERIVADAS
# =========================================================

# Aqui consolidamos as variáveis derivadas que foram sendo testadas ao longo do
# processo. A ideia é trabalhar apenas com variáveis nativas do INEP e com
# proporções construídas a partir delas.
#
# Também limpamos QT_PROF_SEGURANCA. Ao longo dos testes apareceu o valor 88888,
# que claramente funciona como código inválido / extremo e precisa ser tratado
# como ausente, senão destrói qualquer taxa relativa por matrícula.
dados_se <- dados_se %>% 
  mutate(
    QT_PROF_SEGURANCA = if_else(
      QT_PROF_SEGURANCA == 88888,
      NA_real_,
      as.numeric(QT_PROF_SEGURANCA)
    ),
    jovens             = QT_MAT_BAS_11_14 + QT_MAT_BAS_15_17,
    prop_jovem         = if_else(QT_MAT_BAS > 0, jovens / QT_MAT_BAS, NA_real_),
    prop_eja           = if_else(QT_MAT_BAS > 0, QT_MAT_EJA / QT_MAT_BAS, NA_real_),
    prop_crianca       = if_else(QT_MAT_BAS > 0, QT_MAT_BAS_6_10 / QT_MAT_BAS, NA_real_),
    prop_adulto        = if_else(QT_MAT_BAS > 0, QT_MAT_BAS_18_MAIS / QT_MAT_BAS, NA_real_),
    adultos_fora_eja   = QT_MAT_BAS_18_MAIS - QT_MAT_EJA,
    seg_por_100        = if_else(QT_MAT_BAS > 0, (QT_PROF_SEGURANCA / QT_MAT_BAS) * 100, NA_real_)
  )

# =========================================================
# 9. TIPOLOGIA AUXILIAR PELO NOME DA ESCOLA
# =========================================================

# Esta tipologia NÃO entra como critério da classificação final.
# Ela serve como recurso de validação externa do resultado.
#
# Ao longo das conversas, ela foi muito útil para observar se a categoria criada
# só com variáveis nativas do INEP estava aproximando bem aquilo que, pelo nome,
# parecia ser uma unidade socioeducativa ou uma escola regular.
#
# Ela não resolve tudo, porque há muitos nomes ambíguos, mas funciona bem como
# termômetro da coerência do modelo.
dados_se <- dados_se %>% 
  mutate(
    nome_escola_padrao = NO_ENTIDADE %>% 
      str_to_upper() %>% 
      str_squish(),
    tipo_nome = case_when(
      str_detect(nome_escola_padrao, "SOCIO[- ]?EDUC") |
        str_detect(nome_escola_padrao, "CENTRO DE ATEND") |
        str_detect(nome_escola_padrao, "CENTRO ATEND") |
        str_detect(nome_escola_padrao, "INTERNA[TD]") |
        str_detect(nome_escola_padrao, "UIP") |
        str_detect(nome_escola_padrao, "\\bCI\\b") ~ "Nome sugere unidade socioeducativa",
      str_detect(nome_escola_padrao, "^EE\\b") |
        str_detect(nome_escola_padrao, "^EEB\\b") |
        str_detect(nome_escola_padrao, "^EEM\\b") |
        str_detect(nome_escola_padrao, "^EEMTI\\b") |
        str_detect(nome_escola_padrao, "^EEFM\\b") |
        str_detect(nome_escola_padrao, "^ESC\\b") |
        str_detect(nome_escola_padrao, "^CE\\b") |
        str_detect(nome_escola_padrao, "^CED\\b") |
        str_detect(nome_escola_padrao, "^CEDUC\\b") ~ "Nome sugere escola regular",
      TRUE ~ "Nome indefinido"
    )
  )

# Distribuição básica da tipologia auxiliar pelo nome.
dados_se %>% count(tipo_nome)

# =========================================================
# 10. TIPOLOGIA FINAL
# =========================================================

# Esta é a tipologia consolidada a partir dos testes sucessivos.
#
# O caminho até aqui envolveu várias tentativas:
# - primeiro, olhar apenas jovens e adultos;
# - depois, testar a presença de EJA;
# - depois, testar a presença de crianças de 6 a 10 anos;
# - depois, observar o porte da escola (QT_MAT_BAS);
# - e por fim comparar o resultado com a tipologia auxiliar por nome.
#
# Aos poucos fomos percebendo que:
#
# 1) "Socioeducativo predominante" não podia ter EJA;
# 2) a presença de crianças praticamente afastava a hipótese de unidade
#    socioeducativa típica;
# 3) escolas grandes com perfil juvenil acabavam parecendo híbridas;
# 4) e mesmo assim ainda restavam alguns casos-limite, o que mostra um limite
#    real da base, e não só do código.
#
# Por isso, esta tipologia deve ser lida como uma aproximação válida e não como
# uma identificação perfeita do socioeducativo. O ganho dela está justamente em
# tornar explícitas as diferentes configurações institucionais escondidas sob a
# marcação IN_LOCAL_FUNC_SOCIOEDUCATIVO.
dados_se <- dados_se %>% 
  mutate(
    categoria = case_when(
      # 0. Fora do recorte
      # Escolas sem matrículas juvenis no intervalo 11-17.
      prop_jovem == 0 ~ "0. Fora do recorte",
      
      # 1. Socioeducativo predominante
      # Aqui fica o tipo mais próximo do socioeducativo juvenil "típico":
      # sem EJA, sem crianças pequenas e com porte relativamente reduzido.
      QT_MAT_EJA == 0 &
        prop_jovem > 0.5 &
        prop_crianca == 0 &
        QT_MAT_BAS <= 120 ~ "1. Socioeducativo predominante",
      
      # 3. EJA dominante
      # Escolas em que a EJA domina claramente a composição das matrículas.
      prop_eja > 0.8 ~ "3. EJA dominante",
      
      # 4. Socioeducativo + EJA
      # Aqui entram casos com presença juvenil relevante, mas também com EJA.
      # Essa categoria foi importante para captar a heterogeneidade da base.
      QT_MAT_EJA > 0 & prop_jovem > 0.3 ~ "4. Socioeducativo + EJA",
      
      # 5. Híbrido
      # Casos sem EJA, com presença juvenil importante, mas com porte grande.
      # Ao longo dos testes, esse grupo foi aparecendo como um espaço de transição
      # entre o socioeducativo mais típico e escolas regulares / híbridas de maior porte.
      QT_MAT_EJA == 0 &
        prop_jovem > 0.3 &
        QT_MAT_BAS > 120 ~ "5. Híbrido (jovens + adultos / escola grande)",
      
      # 6. Residual
      TRUE ~ "6. Misto / indefinido"
    )
  )

# =========================================================
# 11. DIAGNÓSTICOS GERAIS DA TIPOLOGIA
# =========================================================

# Distribuição das categorias finais.
dados_se %>% count(categoria)

# Cruzamento entre a categoria final e a tipologia auxiliar pelo nome.
# Este é um dos testes mais úteis para avaliar a coerência geral da classificação.
dados_se %>% 
  count(categoria, tipo_nome) %>% 
  pivot_wider(names_from = tipo_nome, values_from = n, values_fill = 0)

# Medidas de porte por categoria.
dados_se %>% 
  group_by(categoria) %>% 
  summarise(
    media_matriculas = mean(QT_MAT_BAS, na.rm = TRUE),
    mediana          = median(QT_MAT_BAS, na.rm = TRUE),
    n                = n(),
    .groups = "drop"
  )

# Medidas de porte segundo a tipologia auxiliar pelo nome.
dados_se %>% 
  group_by(tipo_nome) %>% 
  summarise(
    media_matriculas = mean(QT_MAT_BAS, na.rm = TRUE),
    mediana          = median(QT_MAT_BAS, na.rm = TRUE),
    n                = n(),
    .groups = "drop"
  )

# Inspeção das escolas classificadas como "Socioeducativo predominante".
dados_se %>% 
  filter(categoria == "1. Socioeducativo predominante") %>% 
  select(
    NO_ENTIDADE,
    tipo_nome,
    QT_MAT_BAS,
    QT_MAT_EJA,
    QT_MAT_BAS_6_10,
    QT_MAT_BAS_18_MAIS,
    jovens,
    prop_jovem,
    prop_adulto,
    IN_REGULAR
  ) %>% 
  arrange(QT_MAT_BAS)

# Caso queira olhar especificamente os casos de escola regular que ainda sobraram
# dentro do "Socioeducativo predominante".
dados_se %>% 
  filter(
    categoria == "1. Socioeducativo predominante",
    tipo_nome == "Nome sugere escola regular"
  ) %>% 
  select(NO_ENTIDADE, QT_MAT_BAS, jovens, QT_MAT_BAS_18_MAIS)

# =========================================================
# 12. SEGURANÇA: LIMPEZA E ANÁLISE RELATIVA AO PORTE
# =========================================================

# Em um primeiro momento, a análise de segurança foi feita com base apenas em
# presença / ausência de profissionais de segurança. Depois percebemos que isso
# distorcia a comparação, porque ignorava o tamanho da escola.
#
# Por isso, além de manter a informação binária, passamos a trabalhar também com
# uma taxa relativa por 100 matrículas. Essa taxa deve sempre ser lida com cautela,
# e a mediana costuma ser mais estável do que a média.

# Presença simples de profissionais de segurança por categoria.
dados_se %>% 
  group_by(categoria) %>% 
  summarise(
    escolas_com_seg = sum(QT_PROF_SEGURANCA > 0, na.rm = TRUE),
    proporcao       = mean(QT_PROF_SEGURANCA > 0, na.rm = TRUE),
    .groups = "drop"
  )

# Taxa relativa de profissionais de segurança por 100 matrículas.
dados_se %>% 
  group_by(categoria) %>% 
  summarise(
    media_seg   = mean(seg_por_100, na.rm = TRUE),
    mediana_seg = median(seg_por_100, na.rm = TRUE),
    p75_seg     = quantile(seg_por_100, 0.75, na.rm = TRUE),
    max_seg     = max(seg_por_100, na.rm = TRUE),
    n           = n(),
    .groups = "drop"
  )

# O mesmo por tipo de nome, para fins de comparação externa.
dados_se %>% 
  group_by(tipo_nome) %>% 
  summarise(
    media_seg   = mean(seg_por_100, na.rm = TRUE),
    mediana_seg = median(seg_por_100, na.rm = TRUE),
    p75_seg     = quantile(seg_por_100, 0.75, na.rm = TRUE),
    max_seg     = max(seg_por_100, na.rm = TRUE),
    n           = n(),
    .groups = "drop"
  )

# Conferência dos maiores valores de segurança, para identificar possíveis outliers.
dados_se %>% 
  arrange(desc(QT_PROF_SEGURANCA)) %>% 
  select(categoria, tipo_nome, NO_ENTIDADE, QT_MAT_BAS, QT_PROF_SEGURANCA, seg_por_100) %>% 
  head(20)

# =========================================================
# 13. CONSULTAS EXPLORATÓRIAS ÚTEIS
# =========================================================

# Algumas consultas úteis que podem ser acionadas ao longo da análise.

# Distribuição de EJA nas escolas socioeducativas.
dados_se %>% count(QT_MAT_EJA)

# Conferência de escolas com presença de crianças pequenas.
dados_se %>% count(QT_MAT_BAS_6_10)

# Visão geral de total, EJA e jovens por escola.
dados_se %>% 
  select(CO_ENTIDADE, NO_ENTIDADE, QT_MAT_BAS, QT_MAT_EJA, jovens)

# Distribuição por categoria e UF.
dados_se %>% 
  count(SG_UF, categoria)

# =========================================================
# 14. LEITURA SINTÉTICA DOS RESULTADOS
# =========================================================

# A leitura geral que este script permite sustentar é a seguinte:
#
# - o marcador IN_LOCAL_FUNC_SOCIOEDUCATIVO não identifica um universo homogêneo;
# - dentro dele convivem diferentes arranjos institucionais;
# - a combinação entre faixa etária, EJA e porte escolar permite construir uma
#   tipologia mais útil para análise;
# - a categoria "Socioeducativo predominante" concentra escolas pequenas e com
#   forte peso juvenil, aproximando-se bem daquelas cujo nome sugere unidade
#   socioeducativa;
# - ainda assim, persistem casos-limite, o que mostra um limite empírico da base;
# - e justamente por isso a tipologia não deve ser lida como verdade absoluta,
#   mas como uma reconstrução analítica válida do universo observado.

# Fim do script.
