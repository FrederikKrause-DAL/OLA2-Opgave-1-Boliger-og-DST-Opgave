#Opgave 1.1 - Find tabellen og hent data
# BY3 = folketal i byområder (sammenhængende bebyggelse med mindst 200 indbyggere),
# ikke kommuner. Bebyggelser under 200 indbyggere hører til landdistrikter.

library(dkstat)

by_meta <- dst_meta(table = "BY3", lang = "da")
by_meta$variables
by_meta$values$FOLKARTAET
by_meta$values$Tid

by_filter <- list(
  BYER = "*",
  FOLKARTAET = "Folketal",
  Tid = "2026"
)

bydata <- dst_get_data(table = "BY3", query = by_filter, lang = "da")
nrow(bydata)

# Fjern rækker, der ikke er byer (landdistrikter og personer uden fast bopæl)
bydata <- bydata[!grepl("Landdistrikter|Uden fast bopæl", bydata$BYER), ]
nrow(bydata)

# Fjern rækker uden folketal (fx samlerækken for Hovedstadsområdet)
bydata <- bydata[bydata$value > 0, ]

nrow(bydata)

View(bydata)

#Opgave 1.2 - Kategori variabel
# Kategorierne følger Danmarks Statistiks bystørrelsesgrupper fra byopgørelsen.
# Byer, der er en del af Hovedstadsområdet, samles i én kategori,
# fordi deres eget folketal ikke afspejler, at de ligger i landets største byområde.

bydata$hovedstad <- grepl("del af Hovedstadsområdet", bydata$BYER)

bydata$bycat <- ifelse(bydata$hovedstad | bydata$value >= 100000, "storby",
                       ifelse(bydata$value >= 20000, "større by",
                              ifelse(bydata$value >= 5000, "almindelig by",
                                     ifelse(bydata$value >= 1000, "lille by",
                                            "landsby"))))

table(bydata$bycat)

#Opgave 1.3 - Merge med boligdata

boliger <- read.csv2(file.choose())
nrow(boliger)

# Tilpas bydata: rens bynavne, så de matcher stavemåden i boligdata
bydata$by <- sub("^[0-9]+ [0-9-]+ ", "", bydata$BYER)   # fjern koder foran bynavnet
bydata$by <- sub(" \\(.*\\)", "", bydata$by)            # fjern tekst i parentes
bydata$by <- tolower(bydata$by)                          # små bogstaver
bydata$by <- gsub("ø", "oe", bydata$by)
bydata$by <- gsub("æ", "ae", bydata$by)
bydata$by <- gsub("å", "aa", bydata$by)

# Tilpas boligdata: Boligsiden bruger postdistrikter, DST bruger byområder.
# De største postdistrikter placeres i det byområde, de ligger i.
boliger$by[boliger$by %in% c("hellerup", "charlottenlund")] <- "gentofte"
boliger$by[boliger$by %in% c("virum", "kongens")] <- "lyngby-taarbaek"
boliger$by[boliger$by == "kastrup"] <- "taarnby"
boliger$by[boliger$by == "bagsvaerd"] <- "gladsaxe"
boliger$by[boliger$by == "risskov"] <- "aarhus"

# Tjek for byer med samme navn – ved samme navn beholder vi den største by
sum(duplicated(bydata$by))
bydata <- bydata[order(bydata$value, decreasing = TRUE), ]
bydata_unik <- bydata[!duplicated(bydata$by), ]

# Merge via variablen "by", så bycat kommer med i boligdata
boliger_ny <- merge(boliger, bydata_unik[, c("by", "value", "bycat")], by = "by")

# Tjek: hvor mange boliger fik ikke et match?
nrow(boliger_ny)
ikke_match <- boliger[!boliger$by %in% bydata_unik$by, ]
nrow(ikke_match)
sort(table(ikke_match$by), decreasing = TRUE)[1:10]

#Opgave 1.4 - Plot
library(ggplot2)

# Kategorierne i logisk rækkefølge – fra mindst til størst
boliger_ny$bycat <- factor(boliger_ny$bycat,
                           levels = c("landsby", "lille by", "almindelig by", "større by", "storby"))

# Antal boliger i hver kategori
table(boliger_ny$bycat)

# Figur 1: Antal boliger pr. bykategori
ggplot(boliger_ny, aes(x = bycat)) +
  geom_bar() +
  scale_y_continuous(n.breaks = 10) +
  labs(title = "Antal boliger til salg pr. bykategori",
       x = "Bykategori", y = "Antal boliger")

# Figur 2: Hvor meget dyrere er det at bo i storbyen?
# kvmpris renses til tal – samme metode som i OLA 1
boliger_ny$kvmpris <- as.numeric(gsub("[^0-9]", "", boliger_ny$kvmpris))

median_kvm <- aggregate(kvmpris ~ bycat, data = boliger_ny, FUN = median)
median_kvm

ggplot(median_kvm, aes(x = bycat, y = kvmpris)) +
  geom_col() +
  scale_y_continuous(n.breaks = 10) +
  labs(title = "Median kvadratmeterpris pr. bykategori",
       x = "Bykategori", y = "Kr. pr. m²")
