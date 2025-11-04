# Manuseio de Shapefiles

# Carrega Pacotes --------------------------------------------------------------
  # load_packages()
  library(tidyverse)  #pacote para manipulacao de dados
  library(cluster)    #algoritmo de cluster
  library(readxl)
  library(ggplot2)
  library(dplyr)
  library(writexl)
  library(sf)
  library(sp)

diretorio <- getwd()

# Baixa shape files das terras indígenas (Funai) -------------------------------  
url_ind <- "https://geoserver.funai.gov.br/geoserver/Funai/ows?service=WFS&version=1.0.0&request=GetFeature&typeName=Funai:tis_poligonais&CQL_FILTER=uf_sigla%20LIKE%20%27%25SP%25%27&outputFormat=SHAPE-ZIP"
df_zip <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/shapes/tis_poligonais.zip"
df_pasta <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/shapes/tis_poligonais"

download.file(url = url_ind, 
              destfile = df_zip,
              mode = "wb")               #traz para meu diretorio (vem zipado)

unzip(                                   #Unzipa   
  zipfile = df_zip, exdir = df_pasta)

unlink("shapes/tis_poligonais.zip")

# Manuseio do shape files escolas (gravando em formato simple feature) ---------
# Ler Shapefile escolas municipais 
dir_shp <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/Escolas_municipal/Escolas_municipal.shp"
shp_em  <- st_read(dsn = dir_shp,
                   quiet = TRUE ) 
                   
# Ler  Shapefile escolas estaduais 
dir_shp <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/Escolas_estadual/Escolas_estadual.shp"
shp_ee  <- st_read(dsn = dir_shp,
                   quiet = TRUE ) 
                           
shp_esc_sp <- bind_rows(shp_em, shp_ee)  # Junta escolas estaduais e municipais
# rm(shp_em)
# rm(shp_ee)

names(shp_esc_sp)        # mostrar os nomes de colunas
shp_esc_sp <- shp_esc_sp %>%
  dplyr::select(         # Limpando colunas sem interesse
    -LAT, -LONG, -GEOREF_T, -FONTE, -CAT_ESCP, -QT_MAT_BAS, -QT_MAT_I_1, -QT_MAT_I_2, -QT_MAT_F_1, -QT_MAT_F_2,
    -QT_MAT_CT, -QT_MAT_PRO, -QT_MAT_TEC, -QT_MAT_E_1, -QT_MAT_E_2, -QT_MAT_E_3, -QT_MAT_E_4, -QT_MAT_EJA, -QT_MAT_ESP,
    -CO_DISTRIT, -LOC_DIF, -DS_ENDEREC, -NU_ENDEREC, -DS_COMPLEM, -NO_BAIRRO, -CO_CEP, -TP_SITUACA) 

# Selecionar apenas escolas dos municípios que tem terra indígena
mun_tem_ti <- c("Arco-Íris", "Avaí", "Barão de Antonina", "Bertioga", "Braúna", "Cananéia", "Eldorado", "Iguape",
                "Itanhaém", "Itaporanga", "Itariri", "Miracatu", "Mongaguá", "Osasco", "Pariquera-Açu", 
                "Pedro de Toledo", "Peruíbe", "Praia Grande", "Registro", "Santos", "São Bernardo do Campo", 
                "São Paulo", "São Sebastião", "São Vicente", "Sete Barras", "Tapiraí", "Tupã", "Ubatuba")

shp_esc_sp <- shp_esc_sp %>%                     # mantem apenas escolas dos municipios onde tem T.I.              filter(NO_MUNICIP  %in% mun_tem_ti)
              filter(NO_MUNICIP  %in% mun_tem_ti )

# Plotagem básica de um shapefile (com a geometria ativa) 
plot(sf::st_geometry(shp_esc_sp),
     main = "1. Plot da Geometria ATIVA (geom)", 
     col = sf.colors(10, categorical = TRUE), 
     border = "green")

# Salvando shapefile todas escolas de sp: 


dsn_shp <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/shapes/escolas_sp.shp"
st_write(obj        = shp_esc_sp,        # O objeto Simple Feature (sf) a ser salvo 
         dsn        = dsn_shp,           # Caminho de saída (IMPORTANTE: deve terminar em .shp
         driver     = "ESRI Shapefile",  # O driver padrão para .shp, mas é bom especificar
         delete_dsn = TRUE,              # Opcional: Para substituir o arquivo se ele já existir
         quiet = TRUE  )                 # Opcional: Para não mostrar mensagens de status

warnings()  # Verificar warnings



# Manuseio do shape files de terras indígenas ------------------------------------------------------------

# Ler shape file TIs 
dir_shp <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/shapes/tis_poligonais/tis_poligonaisPolygon.shp"
shp_ind <- st_read(dir_shp, 
                   options = "ENCODING=WINDOWS-1252",  #"ENCODING=UTF-8"
                   quiet = TRUE )                      # Opcional: suprime as mensagens de leitura

names(shp_ind)  # mostrar os nomes de colunas

# Plotar a Coluna de Geometria ESPECÍFICA (não-ativa)
plot(sf::st_geometry(shp_ind),
     col = "blue",        # Cor dos pontos
     add = FALSE)        # Garante que seja um novo plot
    
shp_ind$centroide <- st_centroid(shp_ind$geometry)           # Cria um ponto central no polígono das ásreas indígenas
shp_ind$buffer    <- st_buffer(shp_ind$centroide, dist = 10000) # 'dist' esperada metros
shp_ind$centroide <- NULL

plot(shp_ind$buffer, 
     main = "2. Plot da Coluna ESPECÍFICA (Buffer)", 
     col = "red",        # Cor dos pontos
     add = FALSE)        # Garante que seja um novo plot


# Combinar dados de um shp com bases externas utilizando a função merge(): -----------------------

dir_censo <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/Tabelas/Censo_Indigena_IBGE_2022.xlsx"
censo_ind_sp <- read_xlsx(dir_censo, sheet = 1)   # %>%
   # dplyr::select(-variavel, -uf, -Ano, -Sexo)   # Limpando colunas sem interesse
  
shp_ind <- shp_ind %>%
             left_join(censo_ind_sp, by = "terrai_cod")

shp_ind <- shp_ind %>%  # Deleta colunas sem interesse
  dplyr::select(
    -gid, reestudo_t, -cr, -faixa_fron, -undadm_sig, -dominio_un, -epsg, -modalidade,
    -superficie, -fase_ti, -data_atual, -terrai_nom.y, -uf, -Ano, -Municipio, -reestudo_t,
    -undadm_cod, -undadm_nom) %>%
  rename(terrai_nome = terrai_nom.x,
         Municipio   = municipio_,
         UF          = uf_sigla)

dsn_shp <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/shapes/tis_sp.shp"
st_write(obj        = shp_ind,           # O objeto Simple Feature (sf) a ser salvo 
         dsn        = dsn_shp,           # Caminho de saída (IMPORTANTE: deve terminar em .shp
         driver     = "ESRI Shapefile",  # O driver padrão para .shp, mas é bom especificar
         delete_dsn = TRUE,              # Opcional: Para substituir o arquivo se ele já existir
         quiet = TRUE  )                 # Opcional: Para não mostrar mensagens de status

  warnings()  # Verificar warnings
  
shp_buf <- shp_ind
st_geometry(shp_buf) <- shp_buf$buffer #estabelece nova coluna como geometry principal
shp_buf$geometry <- NULL

dsn_shp <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/shapes/shp_buf.shp"
st_write(obj        = shp_buf,           # O objeto Simple Feature (sf) a ser salvo 
         dsn        = dsn_shp,           # Caminho de saída (IMPORTANTE: deve terminar em .shp
         driver     = "ESRI Shapefile",  # O driver padrão para .shp, mas é bom especificar
         delete_dsn = TRUE,              # Opcional: Para substituir o arquivo se ele já existir
         quiet = TRUE  )                 # Opcional: Para não mostrar mensagens de status


# Salvando o data.frame resultante no arquivo Excel -----------------------

ind_xlsx <- shp_ind

# Transformar colunas de geometria em WKT (texto)
ind_xlsx$geo_area      <- st_as_text(ind_xlsx$geometry)
ind_xlsx$geo_buffer    <- st_as_text(ind_xlsx$buffer)

# limpando colunas de geometria 
ind_xlsx$geometry  <- NULL
ind_xlsx$centroide <- NULL    
ind_xlsx$buffer    <- NULL

dsn_xlsx <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/ind.xlsx"
write_xlsx(ind_xlsx, path = dsn_xlsx)

esc_sp_xlsx <- shp_esc_sp
esc_sp_xlsx$geo_longlat <- st_as_text(esc_sp_xlsx$geometry) # Transformar colunas de geometria em WKT (texto)
esc_sp_xlsx$geometry  <- NULL

dsn_xlsx <- "C:/Users/carlo/Desktop/RProjet _workspace/OBS_Indigena/escolas_sp.xlsx"
write_xlsx(esc_sp_xlsx, path = dsn_xlsx)
