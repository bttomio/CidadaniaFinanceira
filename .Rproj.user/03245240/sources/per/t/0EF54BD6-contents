# ============================================================
# Cidadania Financeira — Coleta e consolidação da Cesta Básica
# ============================================================
# Este script lê as planilhas de coleta de preços (uma subpasta por
# cidade dentro de "data/", com um arquivo .xlsx por mercado/mês),
# calcula o valor mensal da cesta básica, a variação percentual de
# cada produto e o preço médio de cada item, e salva os resultados
# consolidados em .xlsx e .rds — prontos para alimentar o painel
# Shiny (app.R).
#
# COMO ADICIONAR UMA NOVA CIDADE
# -------------------------------
#   1) Crie a pasta data/<NomeDaPasta>/ com as planilhas .xlsx da
#      cidade, seguindo o mesmo padrão das demais (ver README). O mês e
#      o ano vêm do nome do arquivo, ex.: "Outubro 2026 - Koch.xlsx".
#   2) Adicione uma linha ao vetor `cidades` logo abaixo, no formato
#      NomeDaPasta = "Nome de Exibição".
#   3) Rode o script novamente. Nenhuma outra alteração é necessária
#      — o pipeline (leitura, cálculo da cesta, variações, preços)
#      é o mesmo para todas as cidades.
# ============================================================

library(dplyr)
library(readxl)
library(tidyr)
library(stringr)
library(purrr)
library(writexl)

# ------------------------------------------------------------
# 1. Configuração geral
# ------------------------------------------------------------

# Pasta onde estão as subpastas de cada cidade
DATA_DIR <- "data"

# Nome da subpasta em data/ (esquerda) -> nome de exibição usado nas
# tabelas e no painel (direita). Adicione/edite cidades aqui.
cidades <- c(
  Blumenau     = "Blumenau",
  Gaspar       = "Gaspar",
  Brusque      = "Brusque",
  Bombinhas    = "Bombinhas",
  Indaial      = "Indaial",
  Jaragua      = "Jaraguá do Sul",
  Massaranduba = "Massaranduba",
  Navegantes   = "Navegantes",
  Timbo        = "Timbó",
  Balneario    = "Balneário Camboriú",
  Pomerode     = "Pomerode",
  "Itajaí"     = "Itajaí"
)

month_order <- c("Janeiro", "Fevereiro", "Março", "Abril", "Maio", "Junho",
                 "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro")

MONTH_ABBR_NORM <- c(
  JAN = "Janeiro",
  FEV = "Fevereiro",
  MAR = "Março",
  ABR = "Abril",
  MAI = "Maio",
  JUN = "Junho",
  JUL = "Julho",
  AGO = "Agosto",
  SET = "Setembro",
  OUT = "Outubro",
  NOV = "Novembro",
  DEZ = "Dezembro"
)

# Data limite: não gera meses "futuros" na expansão do calendário
data_atual <- Sys.Date()

# Quantidade padrão (por mês, para 1 pessoa adulta) de cada produto da
# cesta básica — metodologia DIEESE, Região 3 (Santa Catarina) — e
# embalagem a que se refere o preço coletado, ambas em kg ou litros.
# Ex.: o preço do café é o do pacote de 0,5 kg; como a cesta pede 0,6 kg,
# entram 1,2 pacotes por mês.
quantidade_data <- tibble::tribble(
  ~Produto,            ~Qtd_mes, ~Embalagem,
  "Arroz tipo 1",      3,        1,
  "Açúcar Refinado",   3,        1,
  "Café em pó",        0.6,      0.5,
  "Farinha de Trigo",  1.5,      1,
  "Feijão Preto",      4.5,      1,
  "Manteiga",          0.75,     0.5,
  "Óleo de Soja",      0.9,      0.9,
  "Carne",             6.6,      1,
  "Pão Francês",       6,        1,
  "Batata",            6,        1,
  "Tomate",            9,        1,
  "Leite",             7.5,      1,
  "Banana",            NA,       1     # calculada por kg_banana()
)

# Banana: a cesta prevê 90 unidades (7,5 dúzias) por mês, mas o preço é
# coletado por kg. O DIEESE converte kg em dúzia com um fator por tipo:
# 1,2 kg para a prata (ou branca) e 1,8 kg para a caturra (ou nanica).
# https://www.dieese.org.br/metodologia/metodologiaCestaBasica2016.pdf
DUZIAS_BANANA    <- 7.5
KG_DUZIA_PRATA   <- 1.2
KG_DUZIA_CATURRA <- 1.8

# ------------------------------------------------------------
# 2. Funções auxiliares
# ------------------------------------------------------------

# Expande um grid com todos os meses (até `data_atual`) para uma
# cidade, opcionalmente cruzando também com uma lista de produtos.
criar_todos_meses <- function(anos, cidade, produtos = NULL) {
  grid <- if (is.null(produtos)) {
    expand.grid(Ano = anos, Mês = month_order, Cidade = cidade, stringsAsFactors = FALSE)
  } else {
    expand.grid(Ano = anos, Mês = month_order, Cidade = cidade, Produto = produtos,
                stringsAsFactors = FALSE)
  }
  
  grid %>%
    mutate(Mês_num = match(Mês, month_order),
           Data = as.Date(paste(Ano, Mês_num, "01", sep = "-"))) %>%
    filter(Data <= data_atual) %>%
    select(-Data, -Mês_num)
}

# Constrói a coluna `Período` (primeiro dia do mês) a partir de Ano e Mês
# (nome em português). Usa match() em vez de lubridate::dmy(), pois dmy()
# depende do locale do sistema para reconhecer nomes de mês em português —
# o que falha silenciosamente (gerando NA) em máquinas sem o locale pt_BR
# instalado (comum em servidores Linux "limpos", Windows sem idioma
# português, ou runners de CI). match() funciona sempre, independente do
# sistema operacional ou do locale configurado.
construir_periodo <- function(ano, mes) {
  as.Date(paste(ano, match(as.character(mes), month_order), "01", sep = "-"))
}

# Remove acentos comuns do português (sem depender de iconv, cujo
# comportamento varia entre sistemas operacionais).
remover_acentos <- function(x) {
  padroes <- c("Á" = "A", "Â" = "A", "Ã" = "A", "À" = "A", "Ä" = "A",
               "É" = "E", "Ê" = "E", "È" = "E", "Ë" = "E",
               "Í" = "I", "Î" = "I", "Ì" = "I", "Ï" = "I",
               "Ó" = "O", "Ô" = "O", "Õ" = "O", "Ò" = "O", "Ö" = "O",
               "Ú" = "U", "Û" = "U", "Ù" = "U", "Ü" = "U",
               "Ç" = "C")
  for (de in names(padroes)) x <- gsub(de, padroes[[de]], x, fixed = TRUE)
  x
}

# Versão de month_order em maiúsculas e sem acento, para comparação
MONTH_ORDER_NORM <- remover_acentos(toupper(month_order))

# Converte diferentes formas de escrever o mês (nome completo em
# qualquer capitalização/acentuação, número com ou sem zero à
# esquerda, ex.: "SETEMBRO", "setembro", "Setembro", "9", "09") para
# o nome padronizado usado em `month_order` (ex.: "Setembro"). Retorna
# NA e avisa se não reconhecer o valor, em vez de falhar silenciosamente.
normalizar_mes <- function(x) {
  x <- trimws(x)
  
  # Formato numérico: "9", "09", "9.0" etc.
  if (grepl("^[0-9]{1,2}(\\.0+)?$", x)) {
    num <- as.integer(round(as.numeric(x)))
    if (!is.na(num) && num >= 1 && num <= 12) return(month_order[num])
    warning(sprintf("Número de mês inválido: '%s'.", x))
    return(NA_character_)
  }
  
  # Formato texto: ignora maiúsculas/minúsculas e acentos
  x_norm <- remover_acentos(toupper(x))
  
  idx <- match(x_norm, MONTH_ORDER_NORM)
  
  if (!is.na(idx)) {
    return(month_order[idx])
  }
  
  # tenta abreviações (JAN, FEV, MAR...)
  if (x_norm %in% names(MONTH_ABBR_NORM)) {
    return(MONTH_ABBR_NORM[[x_norm]])
  }
  
  warning(sprintf(
    "Mês não reconhecido: '%s'. Verifique o cabeçalho da planilha.",
    x
  ))
  
  NA_character_
}

# Normalizar nomes de mercados
normalizar_mercado <- function(x) {
  
  x %>%
    trimws() %>%                         # remove espaços extras
    remover_acentos() %>%                # remove acentos
    toupper() %>%                        # caixa única
    gsub("[[:punct:]]", "", .) %>%
    gsub("\\s+", " ", .) %>%
    sub(" .*", "", .)
  
}

# Lê uma planilha a partir da linha "MERCADO", pulando o que houver antes
# dela (ex.: um "_" digitado por engano na primeira célula).
ler_planilha <- function(arquivo) {
  for (pular in 0:10) {
    tbl <- suppressMessages(read_excel(arquivo, skip = pular))
    if (identical(names(tbl)[1], "MERCADO")) return(tbl)
  }
  stop(sprintf("Cabeçalho 'MERCADO' não encontrado em '%s'.", arquivo))
}

# Mês e ano da coleta. Vale o nome do arquivo ("Outubro 2026 - Koch.xlsx"),
# porque o cabeçalho da planilha às vezes traz erro de digitação ou o mês
# anterior. Se o nome não seguir esse padrão, usa o cabeçalho, em formatos
# como "Setembro / 2026", "SETEMBRO/2026" ou "09/2026".
ler_periodo <- function(arquivo, cabecalho) {
  partes  <- trimws(str_split(cabecalho, "/")[[1]])
  mes_cab <- suppressWarnings(normalizar_mes(partes[1]))
  ano_cab <- partes[2]
  
  nome     <- str_match(basename(arquivo), "^\\s*(\\S+)\\s+(\\d{4})\\s*-")
  mes_nome <- suppressWarnings(normalizar_mes(nome[2]))
  ano_nome <- nome[3]
  
  if (is.na(mes_nome)) {
    if (is.na(mes_cab)) warning(sprintf("Mês não reconhecido em '%s'.", arquivo))
    return(list(mes = mes_cab, ano = ano_cab))
  }
  if (!identical(c(mes_nome, ano_nome), c(mes_cab, ano_cab))) {
    message(sprintf("  Conferir '%s': o cabeçalho diz '%s'; usado o nome do arquivo.",
                    basename(arquivo), cabecalho))
  }
  list(mes = mes_nome, ano = ano_nome)
}

# Converte em número o que foi digitado na planilha, inclusive preços
# gravados como texto ("2.59" ou "2,59"). O que não for número vira NA.
para_numero <- function(x) {
  suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
}

# Células de marcas ou de preços (6ª a 8ª colunas) em uma linha da planilha
celulas <- function(tbl, linha) {
  if (is.na(linha) || linha > nrow(tbl)) return(rep(NA_character_, 3))
  unlist(tbl[linha, 6:8], use.names = FALSE)
}

# Preços digitados para o produto da linha `i`: ficam na linha de baixo ou,
# em algumas planilhas, na própria linha do produto. Ignora vazios e zeros.
precos_digitados <- function(tbl, i) {
  for (linha in c(i + 1, i)) {
    precos <- para_numero(celulas(tbl, linha))
    precos <- precos[!is.na(precos) & precos > 0]
    if (length(precos) > 0) return(precos)
  }
  numeric(0)
}

# Confere a média anotada na planilha com os preços digitados e a recalcula
# quando não batem (média de outro mês, fórmula incompleta, preço gravado
# como texto ou zero no lugar de vazio). Retorna a média e, se for o caso,
# um aviso do que foi feito.
revisar_media <- function(produto, media, embalagem, marcas, precos) {
  resposta <- function(valor, aviso = NA_character_) {
    tibble(Produto = produto, `Preço médio` = round(valor, 2), Aviso = aviso)
  }
  
  if (length(precos) == 0) {
    return(resposta(NA_real_, if (is.na(media)) NA_character_ else "média sem preço digitado, ignorada"))
  }
  if (produto != "Banana" && any(grepl("CATURRA", toupper(marcas)))) {
    return(resposta(NA_real_, "preço da banana na linha de outro produto, ignorado"))
  }
  
  calculada <- mean(precos)
  # Em pacotes de 5 kg, a média da planilha já é por kg
  if (isTRUE(embalagem == 5) || isTRUE(abs(calculada / 5 - media) <= 0.02)) {
    calculada <- calculada / 5
  }
  
  if (isTRUE(abs(calculada - media) <= 0.02)) return(resposta(media))
  # Um preço com mais do dobro do outro sugere erro de digitação no preço
  if (!is.na(media) && max(precos) > 2 * min(precos)) {
    return(resposta(media, "preços muito diferentes entre si, mantida a média da planilha"))
  }
  resposta(calculada, "média recalculada com os preços digitados")
}

# Kg de banana por mês, conforme o tipo anotado na planilha. Se houver mais
# de um tipo, a média é ponderada pelos preços, o que equivale a converter
# cada preço em dúzia antes de tirar a média. Sem o tipo anotado, considera
# a caturra, a mais pesquisada no projeto.
kg_banana <- function(tipos, precos) {
  kg_duzia <- ifelse(grepl("PRATA|BRANCA", remover_acentos(toupper(tipos))),
                     KG_DUZIA_PRATA, KG_DUZIA_CATURRA)
  precos   <- para_numero(precos)
  validos  <- !is.na(precos) & precos > 0
  if (!any(validos)) return(DUZIAS_BANANA * kg_duzia[1])
  DUZIAS_BANANA * weighted.mean(kg_duzia[validos], precos[validos])
}

# Lê uma planilha e organiza as colunas: produto, preço médio, embalagem
# pesquisada, mês/ano, cidade e mercado. Cada produto ocupa duas linhas: a
# primeira tem a embalagem (4ª coluna), as marcas (6ª a 8ª) e a média (9ª);
# a segunda, os preços digitados (6ª a 8ª).
processar_planilha <- function(arquivo, cidade) {
  tbl     <- ler_planilha(arquivo)
  periodo <- ler_periodo(arquivo, names(tbl)[5])
  linhas  <- which(!tbl$MERCADO %in% c(NA, "MERCADO", "Produto"))
  banana  <- match("Banana", tbl$MERCADO)
  
  itens <- map_dfr(linhas, function(i) {
    embalagem <- para_numero(tbl[[4]][i])
    revisar_media(
      produto   = tbl$MERCADO[i],
      media     = para_numero(tbl[[9]][i]),
      embalagem = embalagem,
      marcas    = celulas(tbl, i),
      precos    = precos_digitados(tbl, i)
    ) %>%
      mutate(Qtd_planilha = embalagem)
  })
  
  # Mostra no console o que precisa ser conferido na planilha
  avisos <- filter(itens, !is.na(Aviso))
  for (aviso in unique(avisos$Aviso)) {
    message(sprintf("  Conferir '%s': %s (%s).", basename(arquivo), aviso,
                    paste(avisos$Produto[avisos$Aviso == aviso], collapse = ", ")))
  }
  
  itens %>%
    filter(!is.na(`Preço médio`)) %>%
    select(-Aviso) %>%
    mutate(
      Kg_banana = kg_banana(celulas(tbl, banana), celulas(tbl, banana + 1)),
      `Mês`     = periodo$mes,
      Ano       = periodo$ano,
      Cidade    = cidade,
      Mercado   = names(tbl)[2]
    )
}

# Lê todas as planilhas .xlsx de uma cidade e as empilha em um único
# data frame. Retorna NULL (com aviso) se a pasta não existir ou
# estiver vazia, para que o pipeline possa seguir para as demais cidades.
ler_planilhas_cidade <- function(pasta, cidade, data_dir = DATA_DIR) {
  caminho <- file.path(data_dir, pasta)
  
  if (!dir.exists(caminho)) {
    warning(sprintf("Pasta '%s' não encontrada — cidade '%s' ignorada.", caminho, cidade))
    return(NULL)
  }
  
  file_paths <- list.files(
    path = caminho,
    pattern = "\\.xlsx$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(file_paths) == 0) {
    warning(sprintf("Nenhuma planilha .xlsx em '%s' — cidade '%s' ignorada.", caminho, cidade))
    return(NULL)
  }
  
  map_dfr(file_paths, ~ processar_planilha(.x, cidade))
}

# Preço médio de cada produto no mês, excluindo o menor/maior valor
# entre mercados quando a diferença relativa entre eles for grande
# (> 30%), para reduzir o efeito de outliers pontuais de coleta.
calcular_media_produto <- function(df_cidade) {
  df_cidade %>%
    mutate(Ano = trimws(Ano)) %>%
    group_by(Cidade, Ano, Mês, Produto) %>%
    mutate(
      n_obs     = n(),
      min_value = min(`Preço médio`),
      max_value = max(`Preço médio`),
      diff_rel  = ifelse(max_value == 0, 0, (max_value - min_value) / max_value),
      rank_asc  = rank(`Preço médio`,  ties.method = "first"),
      rank_desc = rank(-`Preço médio`, ties.method = "first")
    ) %>%
    filter(n_obs < 3 | diff_rel <= 0.3 | (rank_asc != 1 & rank_desc != 1)) %>%
    select(-n_obs, -min_value, -max_value, -diff_rel, -rank_asc, -rank_desc) %>%
    summarise(
      `Média (produto)` = mean(`Preço médio`),
      Total = mean(Total),
      .groups = "drop"
    )
}

# Soma o total (já tratado) de cada produto = valor da cesta no mês
calcular_cesta <- function(med_prod) {
  med_prod %>%
    group_by(Cidade, Ano, Mês) %>%
    summarise(Cesta = sum(Total, na.rm = TRUE), .groups = "drop")
}

# Preenche os meses sem coleta (para o calendário ficar completo) e
# calcula a variação percentual mensal da cesta.
expandir_cesta <- function(cesta) {
  anos   <- unique(trimws(cesta$Ano))
  cidade <- unique(cesta$Cidade)
  todos_meses <- criar_todos_meses(anos, cidade)
  
  full_join(cesta, todos_meses, by = c("Ano", "Mês", "Cidade")) %>%
    distinct(Ano, Mês, Cidade, .keep_all = TRUE) %>%
    mutate(Mês = factor(Mês, levels = month_order)) %>%
    arrange(Ano, Mês) %>%
    mutate(
      `Variação (%)` = round((Cesta - lag(Cesta)) / lag(Cesta) * 100, 2),
      Cesta = round(Cesta, 2),
      `Período` = construir_periodo(Ano, Mês)
    )
}

# Variação percentual de cada produto, com TODOS os meses do calendário
# preenchidos (os meses sem coleta ficam como NA — útil para os gráficos).
calcular_var_prod <- function(med_prod) {
  var_prod <- med_prod %>%
    select(Cidade, Ano, Mês, Produto, `Média (produto)` = Total)
  
  anos     <- unique(trimws(var_prod$Ano))
  cidade   <- unique(var_prod$Cidade)
  produtos <- unique(var_prod$Produto)
  todos_meses <- criar_todos_meses(anos, cidade, produtos)
  
  todos_meses %>%
    left_join(var_prod, by = c("Ano", "Mês", "Cidade", "Produto")) %>%
    arrange(Produto, Ano, Mês) %>%
    group_by(Produto) %>%
    mutate(`Variação (%)` = round((`Média (produto)` - lag(`Média (produto)`)) / lag(`Média (produto)`) * 100, 2)) %>%
    ungroup() %>%
    arrange(Ano, Mês) %>%
    mutate(`Período` = construir_periodo(Ano, Mês))
}

# Preço médio e variação de cada produto, apenas nos meses em que
# houve coleta (sem preencher os meses faltantes) — usado na aba "Preços".
calcular_precos <- function(med_prod) {
  med_prod %>%
    select(Cidade, Ano, Mês, Produto, `Média (produto)`) %>%
    arrange(Produto, Ano, Mês) %>%
    group_by(Produto) %>%
    mutate(`Variação (%)` = round((`Média (produto)` - lag(`Média (produto)`)) / lag(`Média (produto)`) * 100, 2)) %>%
    ungroup() %>%
    arrange(Ano, Mês) %>%
    mutate(`Período` = construir_periodo(Ano, Mês))
}

# Executa o pipeline completo (leitura -> cesta -> variações -> preços)
# para uma única cidade. Retorna NULL se não houver dados para ela.
processar_cidade <- function(pasta, cidade, data_dir = DATA_DIR) {
  message(sprintf("Processando %s...", cidade))
  
  df_bruto <- ler_planilhas_cidade(pasta, cidade, data_dir)
  if (is.null(df_bruto)) return(NULL)
  
  df_bruto <- df_bruto %>%
    mutate(
      Mercado = normalizar_mercado(Mercado),
      Produto = gsub("Açucar Refinado", "Açúcar Refinado", Produto)
    )
  
  df_cidade <- df_bruto %>%
    left_join(quantidade_data, by = "Produto") %>%
    mutate(
      # Café, manteiga e óleo têm preço por embalagem: se a planilha usou outro
      # tamanho (ex.: manteiga de 200 g), converte para a embalagem de referência.
      # Nos demais o preço médio já é por kg ou litro, mesmo em pacotes de 5 kg.
      `Preço médio` = ifelse(Embalagem != 1 & coalesce(Qtd_planilha, 0) > 0,
                             round(`Preço médio` * Embalagem / Qtd_planilha, 2),
                             `Preço médio`),
      Qtd_mes = ifelse(Produto == "Banana", Kg_banana, Qtd_mes),
      Total   = `Preço médio` * Qtd_mes / Embalagem,   # gasto mensal com o produto
      Mês     = factor(Mês, levels = month_order)
    ) %>%
    arrange(Ano, Mês)
  
  med_prod <- calcular_media_produto(df_cidade)
  
  list(
    CT       = expandir_cesta(calcular_cesta(med_prod)),
    VAR_PROD = calcular_var_prod(med_prod),
    PRECOS   = calcular_precos(med_prod)
  )
}

# ------------------------------------------------------------
# 3. Processamento de todas as cidades
# ------------------------------------------------------------

resultados <- imap(cidades, ~ processar_cidade(pasta = .y, cidade = .x))
resultados <- compact(resultados)  # remove cidades sem planilhas (NULL)

if (length(resultados) == 0) {
  stop("Nenhuma cidade pôde ser processada. Verifique se a pasta '", DATA_DIR,
       "' contém as subpastas com as planilhas de cada cidade.")
}

CT       <- map_dfr(resultados, "CT")
VAR_PROD <- map_dfr(resultados, "VAR_PROD")
PRECOS   <- map_dfr(resultados, "PRECOS")

# ------------------------------------------------------------
# 4. Exportação dos resultados
# ------------------------------------------------------------

write_xlsx(CT,       path = "CT.xlsx")
write_xlsx(VAR_PROD, path = "VAR_PROD.xlsx")
write_xlsx(PRECOS,   path = "PRECOS.xlsx")

# .rds é mais rápido de ler e preserva os tipos das colunas — é o
# formato consumido pelo app.R
saveRDS(CT,       "CT.rds")
saveRDS(VAR_PROD, "VAR_PROD.rds")
saveRDS(PRECOS,   "PRECOS.rds")

message("Concluído! Cidades processadas: ", paste(names(resultados), collapse = ", "))