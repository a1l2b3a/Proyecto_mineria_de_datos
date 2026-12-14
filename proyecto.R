# CRISP-DM: comprensión y preparación de datos (CPV-2024)
# install.packages(c("data.table","dplyr","tidyr","ggplot2","plotly",
#                    "DT","scales","cluster","flexdashboard"))
library(data.table)

llave <- c("idep", "iprov", "imun", "i00")

# Solo se leen las columnas necesarias (la base de personas es muy grande)
viv <- fread("C:/Users/PCs/OneDrive/Documentos/mineria_datos/data/raw/Base de datos CSV/Vivienda_CPV-2024.csv", sep = ";",
             select = c(llave, "v11_basura"))
per <- fread("C:/Users/PCs/OneDrive/Documentos/mineria_datos/data/raw/Base de datos CSV/Persona_CPV-2024.csv", sep = ";",
             select = c(llave, "p24_parentes", "p26_edad", "dep_res_cod"))

# Universo: viviendas con respuesta válida (1 a 7)
# Diagnóstico de limpieza (antes de filtrar)
n_viv <- nrow(viv)
n_per <- nrow(per)
print(viv[, .N, keyby = v11_basura])   # incluye valores perdidos (NA)

viv <- viv[v11_basura %in% 1:7]
stopifnot(anyDuplicated(viv, by = llave) == 0)   # una fila por vivienda

base <- merge(per, viv, by = llave)
rm(per); gc()

viv[,  c_ut := sprintf("%02d%02d%02d", idep, iprov, imun)]

# 1. Personas por departamento de residencia habitual
dep <- base[dep_res_cod %in% 1:9, .N, by = .(dep = dep_res_cod, met = v11_basura)]

# 2. Viviendas por municipio
mun <- viv[, .N, by = .(c_ut, met = v11_basura)]

# 3. Edad del jefe o jefa de hogar (verificar que 1 = jefa/jefe)
jefes <- base[p24_parentes == 1 & p26_edad >= 15 & p26_edad <= 110]
jefes[, edad := cut(p26_edad, c(14, 24, 34, 44, 54, 64, Inf),
                    labels = c("15-24", "25-34", "35-44",
                               "45-54", "55-64", "65+"))]
edad <- jefes[, .N, by = .(dep = idep, edad, met = v11_basura)]

# 4. Nombres de municipios (lista de códigos del INE)
# clave = departamento*100 + provincia; municipios en orden de código
prov <- c(
  "101"="Sucre,Yotala,Poroma", "102"="Azurduy,Tarvita",
  "103"="Zudáñez,Presto,Mojocoya,Icla", "104"="Padilla,Tomina,Sopachuy,Villa Alcalá,El Villar",
  "105"="Monteagudo,Huacareta", "106"="Tarabuco,Yamparáez",
  "107"="Camargo,San Lucas,Incahuasi,Villa Charcas", "108"="Villa Serrano",
  "109"="Villa Abecia,Culpina,Las Carreras", "110"="Muyupampa,Huacaya,Macharetí",
  "201"="La Paz,Palca,Mecapaca,Achocalla,El Alto",
  "202"="Achacachi,Ancoraimes,Chua Cocani,Huarina,Santiago de Huata,Huatajata",
  "203"="Corocoro,Caquiaviri,Calacoto,Comanche,Charaña,Waldo Ballivián,Nazacara de Pacajes,Callapa",
  "204"="Puerto Acosta,Mocomoco,Puerto Carabuco,Humanata,Escoma",
  "205"="Chuma,Ayata,Aucapata",
  "206"="Sorata,Guanay,Tacacoma,Quiabaya,Combaya,Tipuani,Mapiri,Teoponte",
  "207"="Apolo,Pelechuco",
  "208"="Viacha,Guaqui,Tiahuanacu,Desaguadero,San Andrés de Machaca,Jesús de Machaca,Taraco",
  "209"="Luribay,Sapahaqui,Yaco,Malla,Cairoma",
  "210"="Inquisivi,Quime,Cajuata,Colquiri,Ichoca,Villa Libertad Licoma",
  "211"="Chulumani,Irupana,Yanacachi,Palos Blancos,La Asunta",
  "212"="Pucarani,Laja,Batallas,Puerto Pérez",
  "213"="Sica Sica,Umala,Ayo Ayo,Calamarca,Patacamaya,Colquencha,Collana",
  "214"="Coroico,Coripata", "215"="Ixiamas,San Buenaventura", "216"="Charazani,Curva",
  "217"="Copacabana,San Pedro de Tiquina,Tito Yupanqui",
  "218"="San Pedro de Curahuara,Papel Pampa,Chacarilla",
  "219"="Santiago de Machaca,Catacora", "220"="Caranavi,Alto Beni",
  "301"="Cochabamba", "302"="Aiquile,Pasorapa,Omereque", "303"="Independencia,Morochata,Cocapata",
  "304"="Tarata,Anzaldo,Arbieto,Sacabamba", "305"="Arani,Vacas", "306"="Arque,Tacopaya",
  "307"="Capinota,Santiváñez,Sicaya", "308"="Cliza,Toco,Tolata",
  "309"="Quillacollo,Sipe Sipe,Tiquipaya,Vinto,Colcapirhua", "310"="Sacaba,Colomi,Villa Tunari",
  "311"="Tapacarí", "312"="Totora,Pojo,Pocona,Chimoré,Puerto Villarroel,Entre Ríos",
  "313"="Mizque,Vila Vila,Alalay", "314"="Punata,Villa Rivero,San Benito,Tacachi,Cuchumuela",
  "315"="Bolívar", "316"="Tiraque,Shinahota",
  "401"="Oruro,Caracollo,El Choro,Soracachi", "402"="Challapata,Quillacas",
  "403"="Corque,Choque Cota", "404"="Curahuara de Carangas,Turco",
  "405"="Huachacalla,Escara,Cruz de Machacamarca,Yunguyo de Litoral,Esmeralda",
  "406"="Poopó,Pazña,Antequera", "407"="Huanuni,Machacamarca",
  "408"="Salinas de Garci Mendoza,Pampa Aullagas", "409"="Sabaya,Coipasa,Chipaya",
  "410"="Toledo", "411"="Eucaliptus", "412"="Santiago de Andamarca,Belén de Andamarca",
  "413"="San Pedro de Totora", "414"="Huari", "415"="La Rivera,Todos Santos,Carangas",
  "416"="Huayllamarca",
  "501"="Potosí,Tinguipaya,Yocalla,Urmiri", "502"="Uncía,Chayanta,Llallagua,Chuquihuta",
  "503"="Betanzos,Chaquí,Tacobamba", "504"="Colquechaca,Ravelo,Pocoata,Ocurí",
  "505"="San Pedro de Buena Vista,Toro Toro", "506"="Cotagaita,Vitichi",
  "507"="Sacaca,Caripuyo", "508"="Tupiza,Atocha", "509"="Colcha K,San Pedro de Quemes",
  "510"="San Pablo de Lípez,Mojinete,San Antonio de Esmoruco", "511"="Puna,Caiza D,Ckochas",
  "512"="Uyuni,Tomave,Porco", "513"="Arampampa,Acasio", "514"="Llica,Tahua",
  "515"="Villazón", "516"="San Agustín",
  "601"="Tarija", "602"="Padcaya,Bermejo", "603"="Yacuiba,Caraparí,Villamontes",
  "604"="Uriondo,Yunchará", "605"="San Lorenzo,El Puente", "606"="Entre Ríos",
  "701"="Santa Cruz de la Sierra,Cotoca,Porongo,La Guardia,El Torno", "702"="Warnes,Okinawa Uno",
  "703"="San Ignacio de Velasco,San Miguel de Velasco,San Rafael",
  "704"="Buena Vista,San Carlos,Yapacaní,San Juan de Yapacaní",
  "705"="San José de Chiquitos,Pailón,Roboré", "706"="Portachuelo,Santa Rosa del Sara,Colpa Bélgica",
  "707"="Lagunillas,Charagua,Cabezas,Cuevo,Gutiérrez,Camiri,Boyuibe",
  "708"="Vallegrande,Trigal,Moro Moro,Postrer Valle,Pucará",
  "709"="Samaipata,Pampa Grande,Mairana,Quirusillas",
  "710"="Montero,General Saavedra,Mineros,Fernández Alonso,San Pedro",
  "711"="Concepción,San Javier,San Ramón,San Julián,San Antonio de Lomerío,Cuatro Cañadas",
  "712"="San Matías", "713"="Comarapa,Saipina",
  "714"="Puerto Suárez,Puerto Quijarro,Carmen Rivero Tórrez",
  "715"="Ascensión de Guarayos,Urubichá,El Puente",
  "801"="Trinidad,San Javier", "802"="Riberalta,Guayaramerín",
  "803"="Reyes,San Borja,Santa Rosa,Rurrenabaque", "804"="Santa Ana de Yacuma,Exaltación",
  "805"="San Ignacio de Moxos", "806"="Loreto,San Andrés",
  "807"="San Joaquín,San Ramón,Puerto Siles", "808"="Magdalena,Baures,Huacaraje",
  "901"="Cobija,Porvenir,Bolpebra,Bella Flor", "902"="Puerto Rico,San Pedro,Filadelfia",
  "903"="Puerto Gonzalo Moreno,San Lorenzo,Sena", "904"="Santa Rosa,Ingavi",
  "905"="Nueva Esperanza,Villa Nueva,Santos Mercado")

lista <- strsplit(prov, ",")
ref <- data.table(
  c_ut = sprintf("%06d", rep(as.integer(names(lista)), lengths(lista)) * 100L +
                   sequence(lengths(lista))),
  municipio = unlist(lista, use.names = FALSE))

nom <- merge(data.table(c_ut = unique(mun$c_ut)), ref, by = "c_ut", all.x = TRUE)
nom[is.na(municipio), municipio := paste("Código", c_ut)]
cat("Sin nombre:", nom[startsWith(municipio, "Código"), c_ut], "\n")

# Registro de limpieza para el informe
limpieza <- data.table(
  paso = c("Viviendas leídas", "Viviendas con método válido (1-7)",
           "Personas leídas", "Personas unidas a una vivienda válida",
           "Personas sin departamento de residencia 1-9",
           "Jefes de hogar identificados",
           "Jefes con edad válida (15-110)"),
  registros = c(n_viv, nrow(viv), n_per, nrow(base),
                base[!dep_res_cod %in% 1:9, .N],
                base[p24_parentes == 1, .N], nrow(jefes)))
print(limpieza)

# Solo se guardan tablas agregadas (livianas, se pueden subir a GitHub)
saveRDS(list(dep = dep, mun = mun, edad = edad, nom = nom),
        "mineria_datos/resumen.rds")
fwrite(limpieza, "mineria_datos/limpieza.csv", bom = TRUE)

cat("Municipios en La Paz:", uniqueN(mun[substr(c_ut, 1, 2) == "02", c_ut]), "\n")