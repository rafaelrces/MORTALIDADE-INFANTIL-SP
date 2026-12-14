# MORTALIDADE INFANTIL - Municípios de SP
Análise espacial anual: 2015 a 2024

# 1. PACOTES

pacotes <- c(
  "microdatasus",
  "dplyr",
  "tidyr",
  "purrr",
  "stringr",
  "stringi",
  "lubridate",
  "sf",
  "geobr",
  "spdep",
  "ggplot2",
  "viridis",
  "readr",
  "scales",
  "patchwork"
)

instalar <- pacotes[!pacotes %in% installed.packages()[, "Package"]]

if (length(instalar) > 0) {
  install.packages(instalar)
}

invisible(lapply(pacotes, library, character.only = TRUE))

####################################################
# 2. CONFIGURAÇÕES E PASTAS DE SAÍDA


anos <- 2015:2024

pasta_saida <- "Analise_Mortalidade_Infantil_SP"

pastas <- c(
  "dados",
  "tabelas",
  "mapas",
  "graficos",
  "diagnosticos",
  "objetos"
)

dir.create(
  pasta_saida,
  showWarnings = FALSE,
  recursive = TRUE
)

for (pasta in pastas) {
  dir.create(
    file.path(pasta_saida, pasta),
    showWarnings = FALSE,
    recursive = TRUE
  )
}

set.seed(123)

numero_permutacoes <- 999
nivel_significancia <- 0.05

message(
  "Diretório de resultados: ",
  normalizePath(pasta_saida)
)

####################################################
# 3. FUNÇÕES AUXILIARES


# Padronização do código municipal:
# DATASUS: geralmente 6 dígitos
# IBGE/geobr: geralmente 7 dígitos

codmun6 <- function(x) {
  
  x <- as.character(x)
  
  x <- stringr::str_extract(x, "[0-9]+")
  
  x <- ifelse(
    is.na(x),
    NA_character_,
    stringr::str_pad(x, width = 6, side = "left", pad = "0")
  )
  
  substr(x, 1, 6)
}


# Conversão de datas

converter_data <- function(x) {
  
  if (inherits(x, "Date")) {
    return(x)
  }
  
  x <- as.character(x)
  
  resultado <- suppressWarnings(
    lubridate::ymd(x, quiet = TRUE)
  )
  
  faltantes <- is.na(resultado)
  
  if (any(faltantes)) {
    resultado[faltantes] <- suppressWarnings(
      lubridate::dmy(x[faltantes], quiet = TRUE)
    )
  }
  
  faltantes <- is.na(resultado)
  
  if (any(faltantes)) {
    resultado[faltantes] <- suppressWarnings(
      lubridate::mdy(x[faltantes], quiet = TRUE)
    )
  }
  
  as.Date(resultado)
}


# Identificação de óbito não fetal.
# Aceita códigos 2/02 e rótulos "não fetal".

identificar_nao_fetal <- function(x) {
  
  x <- as.character(x)
  
  x_limpo <- stringi::stri_trans_general(
    tolower(trimws(x)),
    "Latin-ASCII"
  )
  
  x_limpo <- gsub("[[:space:]]+", " ", x_limpo)
  
  x_limpo %in% c("2", "02", "nao fetal") |
    grepl("nao fetal", x_limpo, fixed = TRUE)
}


# Conferência das variáveis necessárias

verificar_variaveis <- function(dados, variaveis, sistema, ano) {
  
  ausentes <- setdiff(variaveis, names(dados))
  
  if (length(ausentes) > 0) {
    stop(
      paste0(
        "Variáveis ausentes em ", sistema,
        " - ano ", ano, ": ",
        paste(ausentes, collapse = ", ")
      )
    )
  }
  
  invisible(TRUE)
}

####################################################
# 4. DOWNLOAD E PROCESSAMENTO DO SIM

dados_sim <- list()

for (ano in anos) {
  
  message("Baixando SIM: ", ano)
  
  bruto <- microdatasus::fetch_datasus(
    year_start = ano,
    year_end = ano,
    uf = "all",
    information_system = "SIM-DO",
    timeout = 600
  )
  
  if (is.null(bruto) || nrow(bruto) == 0) {
    stop("Download do SIM vazio para o ano ", ano)
  }
  
  # CODUFNATU pode gerar aviso de coerção numérica
  # no processamento interno do microdatasus.
  # Essa variável não é utilizada nesta análise.
  #
  # O aviso é tratado aqui, mas as variáveis essenciais
  # são verificadas logo após o processamento.
  
  processado <- suppressWarnings(
    microdatasus::process_sim(bruto)
  )
  
  verificar_variaveis(
    processado,
    c("TIPOBITO", "DTOBITO", "DTNASC", "CODMUNRES"),
    "SIM",
    ano
  )
  
  # Diagnóstico das variáveis efetivamente utilizadas
  
  diagnostico <- data.frame(
    variavel = c("TIPOBITO", "DTOBITO", "DTNASC", "CODMUNRES"),
    total = nrow(processado),
    ausentes = sapply(
      processado[, c("TIPOBITO", "DTOBITO", "DTNASC", "CODMUNRES")],
      function(x) sum(is.na(x))
    )
  )
  
  readr::write_csv(
    diagnostico,
    file.path(
      pasta_saida,
      "diagnosticos",
      paste0("diagnostico_SIM_", ano, ".csv")
    )
  )
  
  # Verificar categorias de TIPOBITO
  
  tabela_tipobito <- as.data.frame(
    table(processado$TIPOBITO, useNA = "ifany")
  )
  
  names(tabela_tipobito) <- c("TIPOBITO", "frequencia")
  
  readr::write_csv(
    tabela_tipobito,
    file.path(
      pasta_saida,
      "diagnosticos",
      paste0("TIPOBITO_", ano, ".csv")
    )
  )
  
  # Converter datas
  
  processado <- processado %>%
    mutate(
      DTOBITO = converter_data(DTOBITO),
      DTNASC = converter_data(DTNASC),
      CODMUN6 = codmun6(CODMUNRES)
    )
  
  # Óbitos não fetais, residentes em SP,
  # com datas válidas e idade inferior a 1 ano.
  
  obitos_ano <- processado %>%
    mutate(
      idade_dias = as.numeric(DTOBITO - DTNASC)
    ) %>%
    filter(
      identificar_nao_fetal(TIPOBITO),
      !is.na(CODMUN6),
      substr(CODMUN6, 1, 2) == "35",
      !is.na(DTOBITO),
      !is.na(DTNASC),
      idade_dias >= 0,
      idade_dias <= 364
    ) %>%
    count(CODMUN6, name = "obitos")
  
  dados_sim[[as.character(ano)]] <- obitos_ano
  
  saveRDS(
    obitos_ano,
    file.path(
      pasta_saida,
      "dados",
      paste0("obitos_SIM_", ano, ".rds")
    )
  )
  
  rm(bruto, processado)
  gc()
}

####################################################
# 5. DOWNLOAD E PROCESSAMENTO DO SINASC

dados_sinasc <- list()

for (ano in anos) {
  
  message("Baixando SINASC: ", ano)
  
  bruto <- microdatasus::fetch_datasus(
    year_start = ano,
    year_end = ano,
    uf = "all",
    information_system = "SINASC",
    timeout = 600
  )
  
  if (is.null(bruto) || nrow(bruto) == 0) {
    stop("Download do SINASC vazio para o ano ", ano)
  }
  
  processado <- suppressWarnings(
    microdatasus::process_sinasc(bruto)
  )
  
  verificar_variaveis(
    processado,
    c("DTNASC", "CODMUNRES"),
    "SINASC",
    ano
  )
  
  processado <- processado %>%
    mutate(
      DTNASC = converter_data(DTNASC),
      CODMUN6 = codmun6(CODMUNRES)
    )
  
  nascimentos_ano <- processado %>%
    filter(
      !is.na(DTNASC),
      !is.na(CODMUN6),
      substr(CODMUN6, 1, 2) == "35",
      lubridate::year(DTNASC) == ano
    ) %>%
    count(CODMUN6, name = "nascidos_vivos")
  
  dados_sinasc[[as.character(ano)]] <- nascimentos_ano
  
  saveRDS(
    nascimentos_ano,
    file.path(
      pasta_saida,
      "dados",
      paste0("nascimentos_SINASC_", ano, ".rds")
    )
  )
  
  rm(bruto, processado)
  gc()
}

####################################################
# 6. CONSOLIDAR ÓBITOS E NASCIMENTOS

obitos <- purrr::imap_dfr(
  dados_sim,
  ~ mutate(.x, ano = as.integer(.y))
)

nascimentos <- purrr::imap_dfr(
  dados_sinasc,
  ~ mutate(.x, ano = as.integer(.y))
)

obitos <- obitos %>%
  group_by(CODMUN6, ano) %>%
  summarise(
    obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  )

nascimentos <- nascimentos %>%
  group_by(CODMUN6, ano) %>%
  summarise(
    nascidos_vivos = sum(nascidos_vivos, na.rm = TRUE),
    .groups = "drop"
  )

####################################################
# 7. MALHA MUNICIPAL DE SÃO PAULO

message("Carregando malha municipal de São Paulo...")

municipios <- geobr::read_municipality(
  code_muni = 35,
  year = 2022,
  simplified = FALSE,
  output = "sf",
  cache = FALSE
)

# Garantir que o resultado seja um objeto sf
municipios <- sf::st_as_sf(municipios)

municipios <- municipios %>%
  mutate(
    CODMUN6 = codmun6(code_muni)
  ) %>%
  arrange(CODMUN6)

# Conferência da quantidade de municípios
if (nrow(municipios) != 645) {
  stop(
    "A malha municipal retornou ",
    nrow(municipios),
    " municípios, em vez de 645. Verifique a malha."
  )
}

message("Malha municipal carregada com sucesso!")
message("Municípios encontrados: ", nrow(municipios))
message("Classe do objeto: ", paste(class(municipios), collapse = ", "))

####################################################
# 8. PAINEL MUNICÍPIO-ANO

# Preserva a geometria municipal.
# Cada município é repetido para os 10 anos.

base_completa <- municipios[
  rep(seq_len(nrow(municipios)), each = length(anos)),
]

base_completa$ano <- rep(
  anos,
  times = nrow(municipios)
)

base_completa <- base_completa %>%
  left_join(
    obitos,
    by = c("CODMUN6", "ano")
  ) %>%
  left_join(
    nascimentos,
    by = c("CODMUN6", "ano")
  ) %>%
  mutate(
    obitos = tidyr::replace_na(obitos, 0),
    nascidos_vivos = tidyr::replace_na(nascidos_vivos, 0),
    
    TMI = ifelse(
      nascidos_vivos > 0,
      (obitos / nascidos_vivos) * 1000,
      NA_real_
    )
  )

# Conferir duplicidades município-ano

duplicidades <- base_completa %>%
  st_drop_geometry() %>%
  count(CODMUN6, ano) %>%
  filter(n > 1)

if (nrow(duplicidades) > 0) {
  stop("Existem duplicidades no painel município-ano.")
}

readr::write_csv(
  base_completa %>% st_drop_geometry(),
  file.path(pasta_saida, "dados", "base_mortalidade_infantil_2015_2024.csv")
)

saveRDS(
  base_completa,
  file.path(pasta_saida, "dados", "base_municipal_com_geometria.rds")
)


# 8.1 CONFERÊNCIA DOS TOTAIS DE ÓBITOS E NASCIDOS VIVOS
# TOTAL ANUAL

conferencia_anual <- base_completa %>%
  sf::st_drop_geometry() %>%
  dplyr::group_by(ano) %>%
  dplyr::summarise(
    total_obitos = sum(obitos, na.rm = TRUE),
    total_nascidos_vivos = sum(nascidos_vivos, na.rm = TRUE),
    taxa_mortalidade_infantil = ifelse(
      total_nascidos_vivos > 0,
      (total_obitos / total_nascidos_vivos) * 1000,
      NA_real_
    ),
    .groups = "drop"
  ) %>%
  dplyr::arrange(ano)

# Exibir resultados anuais
print(conferencia_anual, n = Inf)


# TOTAL ACUMULADO DO PERÍODO 2015-2024

total_periodo <- conferencia_anual %>%
  dplyr::summarise(
    periodo = "2015-2024",
    total_obitos = sum(total_obitos, na.rm = TRUE),
    total_nascidos_vivos = sum(
      total_nascidos_vivos,
      na.rm = TRUE
    ),
    taxa_mortalidade_infantil_periodo =
      (total_obitos / total_nascidos_vivos) * 1000
  )

# Exibir total acumulado
print(total_periodo)


# CONFERIR SE OS DEZ ANOS ESTÃO PRESENTES

if (!identical(
  sort(unique(conferencia_anual$ano)),
  sort(2015:2024)
)) {
  warning("Verifique se todos os anos de 2015 a 2024 estão presentes.")
}


# SALVAR RESULTADOS

readr::write_csv(
  conferencia_anual,
  file.path(
    pasta_saida,
    "dados",
    "Conferencia_Anual_Obitos_Nascidos_Vivos.csv"
  )
)

readr::write_csv(
  total_periodo,
  file.path(
    pasta_saida,
    "dados",
    "Total_Acumulado_Obitos_Nascidos_Vivos_2015_2024.csv"
  )
)

message("Conferência dos totais concluída.")

####################################################
# 9. MATRIZ DE VIZINHANÇA ESPACIAL

vizinhos <- spdep::poly2nb(
  municipios,
  queen = TRUE
)

# Pesos espaciais padronizados por linha

pesos <- spdep::nb2listw(
  vizinhos,
  style = "W",
  zero.policy = TRUE
)


  ####################################################
  # 10. FUNÇÃO DE ANÁLISE ESPACIAL ANUAL - CORRIGIDA
 
  analisar_ano <- function(ano_atual) {
    
    message("Analisando ano: ", ano_atual)
    
   # 10.1 SELEÇÃO DOS DADOS DO ANO
   
    
    dados_ano <- base_completa %>%
      dplyr::filter(ano == ano_atual) %>%
      dplyr::arrange(CODMUN6)
    
    # Municípios com nascidos vivos e TMI calculável
    
    validos <- !is.na(dados_ano$nascidos_vivos) &
      dados_ano$nascidos_vivos > 0 &
      !is.na(dados_ano$TMI)
    
    dados_validos <- dados_ano[validos, ]
    
    if (nrow(dados_validos) < 5) {
      warning("Poucos municípios válidos em ", ano_atual)
      return(NULL)
    }
    
  # 10.2 CRIAR VIZINHANÇA DOS MUNICÍPIOS VÁLIDOS
       
    nb_validos <- spdep::subset.nb(
      vizinhos,
      subset = validos
    )
    
    # Conferir se a vizinhança corresponde aos dados
    
    if (length(nb_validos) != nrow(dados_validos)) {
      stop(
        "Erro: número de vizinhos diferente do número de municípios válidos em ",
        ano_atual
      )
    }
    
    pesos_validos <- spdep::nb2listw(
      nb_validos,
      style = "W",
      zero.policy = TRUE
    )
    
   # 10.3 BAYES EMPÍRICO LOCAL
       
    eb <- spdep::EBlocal(
      ri = as.numeric(dados_validos$obitos),
      ni = as.numeric(dados_validos$nascidos_vivos),
      nb = nb_validos,
      zero.policy = TRUE
    )
    
    # A coluna est contém a taxa suavizada em proporção.
    # Multiplicação por 1.000 para obter a taxa por mil NV.
    
    dados_validos$TMI_EB <- as.numeric(eb$est) * 1000
    
   # 10.4 MORAN GLOBAL
       
    moran_global <- tryCatch({
      
      if (length(unique(dados_validos$TMI_EB)) < 2) {
        stop("Sem variabilidade suficiente para calcular Moran.")
      }
      
      teste <- spdep::moran.test(
        dados_validos$TMI_EB,
        pesos_validos,
        zero.policy = TRUE,
        na.action = na.exclude
      )
      
      data.frame(
        ano = ano_atual,
        Moran_I = unname(teste$estimate[["Moran I statistic"]]),
        expectativa = unname(teste$estimate[["Expectation"]]),
        variancia = unname(teste$estimate[["Variance"]]),
        p_valor = teste$p.value
      )
      
    }, error = function(e) {
      
      warning(
        "Moran Global não calculado em ",
        ano_atual,
        ": ",
        conditionMessage(e)
      )
      
      data.frame(
        ano = ano_atual,
        Moran_I = NA_real_,
        expectativa = NA_real_,
        variancia = NA_real_,
        p_valor = NA_real_
      )
    })
    
   # 10.5 LISA - MORAN LOCAL
      
    lisa <- tryCatch({
      
      spdep::localmoran_perm(
        x = dados_validos$TMI_EB,
        listw = pesos_validos,
        nsim = numero_permutacoes,
        zero.policy = TRUE,
        alternative = "two.sided",
        na.action = na.exclude
      )
      
    }, error = function(e) {
      
      warning(
        "LISA não calculado em ",
        ano_atual,
        ": ",
        conditionMessage(e)
      )
      
      NULL
    })
    
    if (is.null(lisa)) {
      
      dados_validos$TMI_EB <- as.numeric(dados_validos$TMI_EB)
      
      resultado_ano <- dados_ano %>%
        dplyr::select(
          CODMUN6, ano, TMI, obitos, nascidos_vivos
        ) %>%
        dplyr::left_join(
          sf::st_drop_geometry(dados_validos) %>%
            dplyr::select(CODMUN6, TMI_EB),
          by = "CODMUN6"
        ) %>%
        dplyr::mutate(
          LISA_cluster = "Sem teste"
        )
      
      resultado_ano <- municipios %>%
        dplyr::left_join(resultado_ano, by = "CODMUN6")
      
      return(list(
        dados = resultado_ano,
        moran = moran_global,
        clusters = resultado_ano
      ))
    }
    
    lisa <- as.data.frame(lisa)
    
    # Identificar coluna do p-valor
    
    coluna_p <- grep(
      "^Pr",
      names(lisa),
      value = TRUE
    )
    
    coluna_dobrada <- grep(
      "folded",
      coluna_p,
      value = TRUE
    )
    
    if (length(coluna_dobrada) > 0) {
      coluna_p <- coluna_dobrada[1]
    } else if (length(coluna_p) > 0) {
      coluna_p <- coluna_p[length(coluna_p)]
    } else {
      stop(
        "Não foi possível identificar o p-valor do LISA em ",
        ano_atual,
        ". Colunas: ",
        paste(names(lisa), collapse = ", ")
      )
    }
    
    # Associar resultados LISA aos municípios
    
    dados_validos$LISA_I <- lisa$Ii
    dados_validos$LISA_p <- lisa[[coluna_p]]
    
    # Correção de múltiplos testes dentro de cada ano
    
    dados_validos$LISA_p_BH <- p.adjust(
      dados_validos$LISA_p,
      method = "BH"
    )
    
   # 10.6 QUADRANTES LISA
     
    z <- as.numeric(scale(dados_validos$TMI_EB))
    
    lag_z <- as.numeric(
      spdep::lag.listw(
        pesos_validos,
        z,
        zero.policy = TRUE
      )
    )
    
    dados_validos$z_TMI <- z
    dados_validos$lag_z <- lag_z
    
    dados_validos <- dados_validos %>%
      dplyr::mutate(
        LISA_cluster = dplyr::case_when(
          
          is.na(LISA_p_BH) ~ "Sem teste",
          
          LISA_p_BH >= nivel_significancia ~
            "Não significativo",
          
          z_TMI > 0 & lag_z > 0 ~ "Alto-Alto",
          
          z_TMI < 0 & lag_z < 0 ~ "Baixo-Baixo",
          
          z_TMI > 0 & lag_z < 0 ~ "Alto-Baixo",
          
          z_TMI < 0 & lag_z > 0 ~ "Baixo-Alto",
          
          TRUE ~ "Não significativo"
        )
      )
    
   # 10.7 REINCORPORAR RESULTADOS A TODOS OS MUNICÍPIOS
    
    # Retirar a geometria dos dados tabulares antes do join
    
    resultado_ano <- dados_ano %>%
      sf::st_drop_geometry() %>%
      dplyr::select(
        CODMUN6,
        ano,
        TMI,
        obitos,
        nascidos_vivos
      ) %>%
      dplyr::left_join(
        sf::st_drop_geometry(dados_validos) %>%
          dplyr::select(
            CODMUN6,
            TMI_EB,
            LISA_I,
            LISA_p,
            LISA_p_BH,
            z_TMI,
            lag_z,
            LISA_cluster
          ),
        by = "CODMUN6"
      ) %>%
      dplyr::mutate(
        LISA_cluster = tidyr::replace_na(
          LISA_cluster,
          "Sem dados suficientes"
        )
      )
    
    
    # Reincorporar a geometria municipal sem alterar os resultados
    
    resultado_ano <- municipios %>%
      dplyr::select(CODMUN6) %>%
      dplyr::left_join(
        resultado_ano,
        by = "CODMUN6"
      )
    
    resultado_ano <- sf::st_as_sf(resultado_ano)
    
   # 10.8 RETORNAR RESULTADOS
   
    return(list(
      dados = resultado_ano,
      moran = moran_global,
      clusters = resultado_ano
    ))
  }
  
####################################################
# 11. EXECUTAR ANÁLISES ANUAIS

resultados <- purrr::map(
  anos,
  analisar_ano
)

names(resultados) <- as.character(anos)

# Remover resultados nulos, se houver

resultados <- resultados[
  !purrr::map_lgl(resultados, is.null)
]

if (length(resultados) == 0) {
  stop("Nenhum ano foi analisado com sucesso.")
}

####################################################
# 12. CONSOLIDAR RESULTADOS

base_resultados <- purrr::map_dfr(
  resultados,
  ~ .x$dados
)

moran_anual <- purrr::map_dfr(
  resultados,
  ~ .x$moran
)

readr::write_csv(
  base_resultados %>% sf::st_drop_geometry(),
  file.path(
    pasta_saida,
    "tabelas",
    "resultados_LISA_anuais.csv"
  )
)

readr::write_csv(
  moran_anual,
  file.path(
    pasta_saida,
    "tabelas",
    "Moran_Global_anual.csv"
  )
)

####################################################
# 13. ESCALA COMUM PARA OS MAPAS DE TAXA

# Usa o percentil 98 de todos os anos para reduzir
# o efeito de valores extremos na representação.
# Os valores acima do limite são visualmente truncados,
# mas permanecem inalterados nos dados.

limite_tmi <- quantile(
  base_resultados$TMI,
  probs = 0.98,
  na.rm = TRUE
)

limite_eb <- quantile(
  base_resultados$TMI_EB,
  probs = 0.98,
  na.rm = TRUE
)

if (!is.finite(limite_tmi) || limite_tmi <= 0) {
  limite_tmi <- max(base_resultados$TMI, na.rm = TRUE)
}

if (!is.finite(limite_eb) || limite_eb <= 0) {
  limite_eb <- max(base_resultados$TMI_EB, na.rm = TRUE)
}

####################################################
# 14. MAPAS ANUAIS

#for (ano_atual in anos) {
  
#  dados_mapa <- base_resultados %>%
#    filter(ano == ano_atual)
  
# Listas para armazenar os mapas anuais

mapas_brutos <- list()
mapas_bayes <- list()
mapas_lisa <- list()

for (ano_atual in anos) {
  
  # Selecionar os dados do ano
  dados_mapa <- base_resultados %>%
    dplyr::filter(ano == ano_atual)
    
    
  # 14.1 TAXA BRUTA
    
  mapa_bruto <- ggplot(dados_mapa) +
    geom_sf(
      aes(fill = TMI),
      color = "grey70",
      linewidth = 0.08
    ) +
    scale_fill_viridis_c(
      option = "C",
      direction = 1,
      name = "Óbitos por\n1.000 NV",
      limits = c(0, limite_tmi),
      oob = scales::squish,
      na.value = "grey90"
    ) +
    labs(
      title = paste(
        "Mortalidade infantil - taxa bruta",
        ano_atual
      ),
      subtitle = "Municípios do estado de São Paulo",
      caption = "Fonte: SIM, SINASC e IBGE."
    ) +
    theme_void() +
    theme(
      plot.title = element_text(
        size = 13,
        face = "bold"
      ),
      legend.position = "right"
    )
  
  ggsave(
    filename = file.path(
      pasta_saida,
      "mapas",
      paste0("TMI_bruta_", ano_atual, ".png")
    ),
    plot = mapa_bruto,
    width = 10,
    height = 9,
    dpi = 300
  )
  
  # Armazenar mapa bruto do ano
  mapas_brutos[[as.character(ano_atual)]] <- mapa_bruto
  
  # 14.2 TAXA BAYESIANA
  
  mapa_eb <- ggplot(dados_mapa) +
    geom_sf(
      aes(fill = TMI_EB),
      color = "grey70",
      linewidth = 0.08
    ) +
    scale_fill_viridis_c(
      option = "C",
      direction = 1,
      name = "Óbitos por\n1.000 NV",
      limits = c(0, limite_eb),
      oob = scales::squish,
      na.value = "grey90"
    ) +
    labs(
      title = paste(
        "Mortalidade infantil - Bayes Empírico Local",
        ano_atual
      ),
      subtitle = "Municípios do estado de São Paulo",
      caption = "Fonte: SIM, SINASC e IBGE."
    ) +
    theme_void() +
    theme(
      plot.title = element_text(
        size = 13,
        face = "bold"
      ),
      legend.position = "right"
    )
  
  ggsave(
    filename = file.path(
      pasta_saida,
      "mapas",
      paste0("TMI_Bayes_", ano_atual, ".png")
    ),
    plot = mapa_eb,
    width = 10,
    height = 9,
    dpi = 300
  )
  
  # Armazenar mapa Bayes do ano
  mapas_bayes[[as.character(ano_atual)]] <- mapa_eb
  
  # 14.3 MAPA LISA

  mapa_lisa <- ggplot(dados_mapa) +
    geom_sf(
      aes(fill = LISA_cluster),
      color = "grey70",
      linewidth = 0.08
    ) +
    scale_fill_manual(
      values = c(
        "Alto-Alto" = "#D7191C",
        "Baixo-Baixo" = "#2C7BB6",
        "Alto-Baixo" = "#FDAE61",
        "Baixo-Alto" = "#ABD9E9",
        "Não significativo" = "grey85",
        "Sem dados suficientes" = "white",
        "Sem teste" = "white"
      ),
      drop = FALSE,
      na.value = "white",
      name = "Padrão LISA"
    ) +
    labs(
      title = as.character(ano_atual)
    ) +
    theme_void() +
    theme(
      plot.title = element_text(
        size = 13,
        face = "bold",
        hjust = 0.5
      ),
      legend.position = "right"
    )
  
  # Salvar mapa individual
  ggsave(
    filename = file.path(
      pasta_saida,
      "mapas",
      paste0("LISA_", ano_atual, ".png")
    ),
    plot = mapa_lisa,
    width = 10,
    height = 9,
    dpi = 300
  )
  
  # ARMAZENAR MAPA LISA DENTRO DO LOOP
  mapas_lisa[[as.character(ano_atual)]] <- mapa_lisa
  
} # FIM DO LOOP FOR

# 14.4 PRANCHAS COMPARATIVAS DOS MAPAS (2015-2024)

if (!requireNamespace("patchwork", quietly = TRUE)) {
  install.packages("patchwork")
}

# 14.4.1 ORGANIZAR OS MAPAS EM ORDEM CRONOLÓGICA

mapas_brutos <- mapas_brutos[as.character(anos)]
mapas_bayes  <- mapas_bayes[as.character(anos)]
mapas_lisa   <- mapas_lisa[as.character(anos)]

# 14.4.2 CONFERIR O ARMAZENAMENTO

n_brutos <- length(Filter(
  function(x) inherits(x, "ggplot"),
  mapas_brutos
))

n_bayes <- length(Filter(
  function(x) inherits(x, "ggplot"),
  mapas_bayes
))

n_lisa <- length(Filter(
  function(x) inherits(x, "ggplot"),
  mapas_lisa
))

cat("Mapas brutos:", n_brutos, "\n")
cat("Mapas Bayes:", n_bayes, "\n")
cat("Mapas LISA:", n_lisa, "\n")

if (n_brutos != length(anos)) {
  stop("Quantidade incorreta de mapas de taxa bruta.")
}

if (n_bayes != length(anos)) {
  stop("Quantidade incorreta de mapas Bayes.")
}

if (n_lisa != length(anos)) {
  stop("Quantidade incorreta de mapas LISA.")
}

# 14.4.3 MANTER SOMENTE O ANO NOS MAPAS INDIVIDUAIS

mapas_brutos <- lapply(
  seq_along(mapas_brutos),
  function(i) {
    mapas_brutos[[i]] +
      ggplot2::labs(title = as.character(anos[i]))
  }
)

mapas_bayes <- lapply(
  seq_along(mapas_bayes),
  function(i) {
    mapas_bayes[[i]] +
      ggplot2::labs(title = as.character(anos[i]))
  }
)

mapas_lisa <- lapply(
  seq_along(mapas_lisa),
  function(i) {
    mapas_lisa[[i]] +
      ggplot2::labs(title = as.character(anos[i]))
  }
)

# 14.4.4 PRANCHA - TAXA BRUTA

prancha_bruta <- patchwork::wrap_plots(
  mapas_brutos,
  ncol = 5,
  guides = "collect"
) +
  patchwork::plot_annotation(
    title = "Mortalidade Infantil - Taxa Bruta",
    subtitle = "Municípios do Estado de São Paulo | 2015-2024",
    caption = "Fonte: SIM, SINASC e IBGE."
  ) &
  ggplot2::theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 18,
      face = "bold",
      hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 12,
      hjust = 0.5
    ),
    plot.caption = element_text(
      size = 10,
      hjust = 0.5
    )
  )

ggplot2::ggsave(
  filename = file.path(
    pasta_saida, "mapas",
    "Prancha_TMI_Bruta_2015_2024.png"
  ),
  plot = prancha_bruta,
  width = 20,
  height = 12,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  filename = file.path(
    pasta_saida, "mapas",
    "Prancha_TMI_Bruta_2015_2024.pdf"
  ),
  plot = prancha_bruta,
  width = 20,
  height = 12,
  bg = "white"
)


# 14.4.5 PRANCHA - TAXA BAYESIANA

prancha_bayes <- patchwork::wrap_plots(
  mapas_bayes,
  ncol = 5,
  guides = "collect"
) +
  patchwork::plot_annotation(
    title = "Mortalidade Infantil - Bayes Empírico Local",
    subtitle = "Municípios do Estado de São Paulo | 2015-2024",
    caption = "Fonte: SIM, SINASC e IBGE."
  ) &
  ggplot2::theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 18,
      face = "bold",
      hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 12,
      hjust = 0.5
    ),
    plot.caption = element_text(
      size = 10,
      hjust = 0.5
    )
  )

ggplot2::ggsave(
  filename = file.path(
    pasta_saida, "mapas",
    "Prancha_TMI_Bayes_2015_2024.png"
  ),
  plot = prancha_bayes,
  width = 20,
  height = 12,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  filename = file.path(
    pasta_saida, "mapas",
    "Prancha_TMI_Bayes_2015_2024.pdf"
  ),
  plot = prancha_bayes,
  width = 20,
  height = 12,
  bg = "white"
)


# 14.4.6 PRANCHA - LISA

prancha_lisa <- patchwork::wrap_plots(
  mapas_lisa,
  ncol = 5,
  guides = "collect"
) +
  patchwork::plot_annotation(
    title = "Clusters Espaciais LISA - Mortalidade Infantil",
    subtitle = "Municípios do Estado de São Paulo | 2015-2024",
    caption = "999 permutações; p ajustado por BH; significância de 5%."
  ) &
  ggplot2::theme(
    legend.position = "bottom",
    plot.title = element_text(
      size = 18,
      face = "bold",
      hjust = 0.5
    ),
    plot.subtitle = element_text(
      size = 12,
      hjust = 0.5
    ),
    plot.caption = element_text(
      size = 9,
      hjust = 0.5
    )
  )

ggplot2::ggsave(
  filename = file.path(
    pasta_saida, "mapas",
    "Prancha_TMI_LISA_2015_2024.png"
  ),
  plot = prancha_lisa,
  width = 20,
  height = 12,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  filename = file.path(
    pasta_saida, "mapas",
    "Prancha_TMI_LISA_2015_2024.pdf"
  ),
  plot = prancha_lisa,
  width = 20,
  height = 12,
  bg = "white"
)


# 14.4.7 CONFERÊNCIA FINAL

message("As três pranchas comparativas foram salvas com sucesso.")

print(prancha_bruta)
print(prancha_bayes)
print(prancha_lisa)

# 14.5 MAPAS DA DISTRIBUIÇÃO ABSOLUTA DOS ÓBITOS INFANTIS

# Criar pasta de saída
dir.create(
  file.path(pasta_saida, "mapas"),
  recursive = TRUE,
  showWarnings = FALSE
)

# Lista para armazenar os mapas
mapas_obitos_absolutos <- list()

# Limite máximo comum para todos os anos
limite_obitos <- max(
  base_resultados$obitos,
  na.rm = TRUE
)

# 14.5.1 CONSTRUÇÃO DOS MAPAS ANUAIS

for (ano_atual in anos) {

  dados_mapa <- base_resultados %>%
    dplyr::filter(ano == ano_atual)

  mapa_obitos <- ggplot2::ggplot(dados_mapa) +

    ggplot2::geom_sf(
      ggplot2::aes(fill = obitos),
      color = "grey70",
      linewidth = 0.08
    ) +

    ggplot2::scale_fill_viridis_c(
      option = "C",
      direction = 1,
      name = "Número de\nóbitos",
      limits = c(0, limite_obitos),
      oob = scales::squish,
      na.value = "grey90"
    ) +

    ggplot2::labs(
      title = as.character(ano_atual)
    ) +

    ggplot2::theme_void() +

    ggplot2::theme(
      plot.title = ggplot2::element_text(
        size = 13,
        face = "bold",
        hjust = 0.5
      ),
      legend.position = "right"
    )

  # Salvar mapa individual
  ggplot2::ggsave(
    filename = file.path(
      pasta_saida,
      "mapas",
      paste0("Obitos_absolutos_", ano_atual, ".png")
    ),
    plot = mapa_obitos,
    width = 10,
    height = 9,
    dpi = 300,
    bg = "white"
  )

  # Armazenar mapa
  mapas_obitos_absolutos[[as.character(ano_atual)]] <-
    mapa_obitos
}

# 14.5.2 ORGANIZAR PRANCHA COMPARATIVA

mapas_obitos_absolutos <-
  mapas_obitos_absolutos[as.character(anos)]

# Conferir quantidade de mapas
if (length(mapas_obitos_absolutos) != length(anos)) {
  stop("Nem todos os mapas anuais foram criados.")
}

prancha_obitos_absolutos <- patchwork::wrap_plots(
  mapas_obitos_absolutos,
  ncol = 5,
  guides = "collect"
) +

  patchwork::plot_annotation(
    title = "Distribuição Espacial dos Óbitos Infantis",
    subtitle = "Número absoluto de óbitos por município | São Paulo, 2015-2024",
    caption = "Fonte: Sistema de Informação sobre Mortalidade (SIM)."
  ) &

  ggplot2::theme(
    legend.position = "bottom",
    plot.title = ggplot2::element_text(
      size = 18,
      face = "bold",
      hjust = 0.5
    ),
    plot.subtitle = ggplot2::element_text(
      size = 12,
      hjust = 0.5
    ),
    plot.caption = ggplot2::element_text(
      size = 10,
      hjust = 0.5
    )
  )

# 14.5.3 SALVAR PRANCHA EM PNG E PDF

ggplot2::ggsave(
  filename = file.path(
    pasta_saida,
    "mapas",
    "Prancha_Obitos_Absolutos_2015_2024.png"
  ),
  plot = prancha_obitos_absolutos,
  width = 20,
  height = 12,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  filename = file.path(
    pasta_saida,
    "mapas",
    "Prancha_Obitos_Absolutos_2015_2024.pdf"
  ),
  plot = prancha_obitos_absolutos,
  width = 20,
  height = 12,
  bg = "white"
)

# Exibir prancha
print(prancha_obitos_absolutos)

message(
  "Prancha de distribuição absoluta dos óbitos infantis salva com sucesso!"
)

####################################################
# 15. RECORRÊNCIA TEMPORAL DOS CLUSTERS


# Considera como ano válido aquele em que o município
# efetivamente recebeu um p-valor LISA.
#
# Isso evita usar como denominador anos sem teste válido.

recorrencia <- base_resultados %>%
  st_drop_geometry() %>%
  group_by(CODMUN6) %>%
  summarise(
    
    anos_com_teste = sum(
      !is.na(LISA_p_BH)
    ),
    
    anos_alto_alto = sum(
      LISA_cluster == "Alto-Alto",
      na.rm = TRUE
    ),
    
    anos_baixo_baixo = sum(
      LISA_cluster == "Baixo-Baixo",
      na.rm = TRUE
    ),
    
    anos_alto_baixo = sum(
      LISA_cluster == "Alto-Baixo",
      na.rm = TRUE
    ),
    
    anos_baixo_alto = sum(
      LISA_cluster == "Baixo-Alto",
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    
    proporcao_alto_alto = ifelse(
      anos_com_teste > 0,
      anos_alto_alto / anos_com_teste,
      NA_real_
    ),
    
    classe_recorrencia = case_when(
      
      anos_alto_alto == 0 ~ "Nenhuma",
      
      anos_alto_alto >= 1 &
        anos_alto_alto <= 3 ~ "Baixa (1-3 anos)",
      
      anos_alto_alto >= 4 &
        anos_alto_alto <= 6 ~ "Moderada (4-6 anos)",
      
      anos_alto_alto >= 7 ~ "Alta (7-10 anos)",
      
      TRUE ~ NA_character_
    )
  )

recorrencia_mapa <- municipios %>%
  left_join(
    recorrencia,
    by = "CODMUN6"
  )

readr::write_csv(
  recorrencia,
  file.path(
    pasta_saida,
    "tabelas",
    "recorrencia_clusters.csv"
  )
)


####################################################
# 16. MAPA DE RECORRÊNCIA ALTO-ALTO

mapa_recorrencia <- ggplot(recorrencia_mapa) +
  geom_sf(
    aes(fill = classe_recorrencia),
    color = "grey70",
    linewidth = 0.08
  ) +
  scale_fill_manual(
    values = c(
      "Nenhuma" = "grey90",
      "Baixa (1-3 anos)" = "#FEE08B",
      "Moderada (4-6 anos)" = "#FC8D59",
      "Alta (7-10 anos)" = "#D7191C"
    ),
    na.value = "white",
    drop = FALSE,
    name = "Recorrência"
  ) +
  labs(
    title = "Recorrência temporal de clusters Alto-Alto",
    subtitle = "Mortalidade infantil - São Paulo, 2015 a 2024",
    caption = paste(
      "Número de anos com associação espacial Alto-Alto",
      "estatisticamente significativa."
    )
  ) +
  theme_void() +
  theme(
    plot.title = element_text(
      size = 13,
      face = "bold"
    ),
    legend.position = "right"
  )

ggsave(
  filename = file.path(
    pasta_saida,
    "mapas",
    "Recorrencia_Alto_Alto_2015_2024.png"
  ),
  plot = mapa_recorrencia,
  width = 10,
  height = 9,
  dpi = 300
)

####################################################
# 17. GRÁFICO DO MORAN GLOBAL

grafico_moran <- ggplot(
  moran_anual,
  aes(
    x = ano,
    y = Moran_I
  )
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.5) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  scale_x_continuous(
    breaks = anos
  ) +
  labs(
    title = "Autocorrelação espacial global anual",
    subtitle = "Moran Global da taxa Bayesiana Empírica Local",
    x = "Ano",
    y = "Índice de Moran"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

ggsave(
  filename = file.path(
    pasta_saida,
    "graficos",
    "Moran_Global_2015_2024.png"
  ),
  plot = grafico_moran,
  width = 10,
  height = 6,
  dpi = 300
)

# 17.1 DISTRIBUIÇÃO ANUAL DOS ÓBITOS

# Somar os óbitos de todos os municípios por ano
distribuicao_anual <- base_resultados %>%
  sf::st_drop_geometry() %>%
  dplyr::group_by(ano) %>%
  dplyr::summarise(
    total_obitos = sum(obitos, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(ano)

# Criar gráfico de barras
grafico_obitos_anuais <- ggplot2::ggplot(
  distribuicao_anual,
  ggplot2::aes(
    x = factor(ano),
    y = total_obitos
  )
) +
  ggplot2::geom_col(
    fill = "#2878A5",
    width = 0.7
  ) +
  ggplot2::geom_text(
    ggplot2::aes(
      label = scales::label_number(
        big.mark = ".",
        decimal.mark = ","
      )(total_obitos)
    ),
    vjust = -0.4,
    size = 3.5
  ) +
  ggplot2::scale_y_continuous(
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    ),
    expand = ggplot2::expansion(mult = c(0, 0.15))
  ) +
  ggplot2::labs(
    title = "Distribuição anual dos óbitos infantis",
    subtitle = "Estado de São Paulo, 2015–2024",
    x = "Ano",
    y = "Número de óbitos",
    caption = "Fonte: Sistema de Informações sobre Mortalidade (SIM)."
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      size = 15,
      face = "bold"
    ),
    plot.subtitle = ggplot2::element_text(size = 11),
    axis.title = ggplot2::element_text(face = "bold"),
    axis.text = ggplot2::element_text(size = 10),
    panel.grid.minor = ggplot2::element_blank()
  )

# Exibir gráfico
print(grafico_obitos_anuais)

# Garantir existência da pasta
dir.create(
  file.path(pasta_saida, "graficos"),
  showWarnings = FALSE,
  recursive = TRUE
)

# Salvar PNG
ggplot2::ggsave(
  filename = file.path(
    pasta_saida,
    "graficos",
    "Distribuicao_Anual_Obitos_2015_2024.png"
  ),
  plot = grafico_obitos_anuais,
  width = 12,
  height = 7,
  dpi = 300
)

# Salvar PDF
ggplot2::ggsave(
  filename = file.path(
    pasta_saida,
    "graficos",
    "Distribuicao_Anual_Obitos_2015_2024.pdf"
  ),
  plot = grafico_obitos_anuais,
  width = 12,
  height = 7
)

# Salvar tabela com os totais anuais
readr::write_csv(
  distribuicao_anual,
  file.path(
    pasta_saida,
    "dados",
    "Distribuicao_Anual_Obitos_2015_2024.csv"
  )
)

####################################################
# 18. TABELA RESUMO ANUAL


resumo_anual <- base_resultados %>%
  st_drop_geometry() %>%
  group_by(ano) %>%
  summarise(
    
    municipios = n(),
    
    municipios_com_nascimentos = sum(
      nascidos_vivos > 0,
      na.rm = TRUE
    ),
    
    total_obitos = sum(
      obitos,
      na.rm = TRUE
    ),
    
    total_nascidos_vivos = sum(
      nascidos_vivos,
      na.rm = TRUE
    ),
    
    TMI_estadual = ifelse(
      total_nascidos_vivos > 0,
      total_obitos / total_nascidos_vivos * 1000,
      NA_real_
    ),
    
    municipios_alto_alto = sum(
      LISA_cluster == "Alto-Alto",
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  left_join(
    moran_anual,
    by = "ano"
  )

readr::write_csv(
  resumo_anual,
  file.path(
    pasta_saida,
    "dados",
    "resumo_anual.csv"
  )
)


####################################################
# 19. DIAGNÓSTICOS FINAIS

# Conferir municípios e anos

diagnostico_final <- base_resultados %>%
  st_drop_geometry() %>%
  group_by(ano) %>%
  summarise(
    total_municipios = n(),
    municipios_com_TMI = sum(!is.na(TMI)),
    municipios_com_EB = sum(!is.na(TMI_EB)),
    municipios_com_LISA = sum(!is.na(LISA_p_BH)),
    municipios_alto_alto = sum(
      LISA_cluster == "Alto-Alto",
      na.rm = TRUE
    ),
    .groups = "drop"
  )

readr::write_csv(
  diagnostico_final,
  file.path(
    pasta_saida,
    "diagnosticos",
    "diagnostico_final_anual.csv"
  )
)

print(resumo_anual)
print(diagnostico_final)
print(moran_anual)

message(
  "ANÁLISE CONCLUÍDA. Resultados salvos em: ",
  normalizePath(pasta_saida)
)

####################################################
# 20. SALVAMENTO COMPLETO DOS RESULTADOS


message("Iniciando salvamento final...")


# 20.1 TABELAS CSV


readr::write_csv(
  sf::st_drop_geometry(base_completa),
  file.path(pasta_saida, "tabelas", "base_municipal_completa.csv")
)

readr::write_csv(
  sf::st_drop_geometry(base_resultados),
  file.path(pasta_saida, "tabelas", "resultados_municipais_anuais.csv")
)

readr::write_csv(
  moran_anual,
  file.path(pasta_saida, "tabelas", "moran_global_anual.csv")
)

readr::write_csv(
  recorrencia,
  file.path(pasta_saida, "tabelas", "recorrencia_clusters.csv")
)

readr::write_csv(
  resumo_anual,
  file.path(pasta_saida, "tabelas", "resumo_anual.csv")
)

readr::write_csv(
  diagnostico_final,
  file.path(pasta_saida, "tabelas", "diagnostico_final.csv")
)

readr::write_csv(
  obitos,
  file.path(pasta_saida, "tabelas", "obitos_municipais.csv")
)

readr::write_csv(
  nascimentos,
  file.path(pasta_saida, "tabelas", "nascimentos_municipais.csv")
)


# 20.2 OBJETOS RDS

objetos_salvar <- list(
  base_completa = base_completa,
  base_resultados = base_resultados,
  resultados = resultados,
  moran_anual = moran_anual,
  recorrencia = recorrencia,
  recorrencia_mapa = recorrencia_mapa,
  resumo_anual = resumo_anual,
  diagnostico_final = diagnostico_final,
  municipios = municipios,
  obitos = obitos,
  nascimentos = nascimentos
)

for (nome in names(objetos_salvar)) {
  
  saveRDS(
    objetos_salvar[[nome]],
    file.path(
      pasta_saida,
      "objetos",
      paste0(nome, ".rds")
    )
  )
}


# 20.3 BASES GEOGRÁFICAS - GEOPACKAGE

sf::st_write(
  base_resultados,
  file.path(pasta_saida, "dados", "resultados_municipais.gpkg"),
  delete_dsn = TRUE,
  quiet = TRUE
)

sf::st_write(
  recorrencia_mapa,
  file.path(pasta_saida, "dados", "recorrencia_municipal.gpkg"),
  delete_dsn = TRUE,
  quiet = TRUE
)


# 20.4 GRÁFICO MORAN EM PDF


ggplot2::ggsave(
  filename = file.path(
    pasta_saida,
    "graficos",
    "Moran_Global_2015_2024.pdf"
  ),
  plot = grafico_moran,
  width = 10,
  height = 6
)


# 20.5 CONFERÊNCIA DOS ARQUIVOS


arquivos_salvos <- list.files(
  pasta_saida,
  recursive = TRUE,
  full.names = TRUE
)

arquivos_salvos <- arquivos_salvos[
  file.info(arquivos_salvos)$isdir %in% FALSE
]

relatorio_arquivos <- data.frame(
  arquivo = basename(arquivos_salvos),
  caminho = normalizePath(
    arquivos_salvos,
    winslash = "/",
    mustWork = FALSE
  ),
  tamanho_MB = round(
    file.info(arquivos_salvos)$size / 1024^2,
    3
  )
)

readr::write_csv(
  relatorio_arquivos,
  file.path(
    pasta_saida,
    "diagnosticos",
    "relacao_arquivos_salvos.csv"
  )
)


# 20.6 MENSAGEM FINAL


message("------------------------------------------")
message("ANÁLISE E SALVAMENTO CONCLUÍDOS")
message("------------------------------------------")

message(
  "Diretório: ",
  normalizePath(pasta_saida)
)

message(
  "Quantidade de arquivos: ",
  length(arquivos_salvos)
)

message("------------------------------------------")

print(
  relatorio_arquivos,
  row.names = FALSE
)
