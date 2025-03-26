# Lade notwendige Bibliotheken
library(tidyverse)
library(maps)
library(viridis)
library(ggplot2)
library(reshape2)
library(countrycode)
library(ggrepel)
library(plotly)
library(dplyr)
library(wordcloud2)
library(tidytext)
library(readxl)
library(corrplot)
library(igraph)


# Einlesen des CSV-Datensatzes
data <- read.csv("most_dangerous_countries_for_women_2024.csv")
head(data)
summary(data)
colnames(data)

# Neue Spalte für die Kontinente hinzugefügt.
data$Continent <- countrycode(data$country, origin = "country.name", destination = "continent")
head(data)
summary(data)


# 1) Ermitteln der 5 sichersten und 5 gefährlichsten Länder pro Kontinent
top5_safe_dangerous <- data %>%
  group_by(Continent) %>%
  
  # Sicherste 5 Länder pro Kontinent (höchste Scores)
  slice_max(MostDangerousCountriesForWomen_WomenPeaceAndSecurityIndex_Score_2023, n = 5) %>%
  mutate(Safety = "Safest") %>%
  
  # Gefährlichste 5 Länder pro Kontinent (niedrigste Scores)
  bind_rows(
    data %>%
      group_by(Continent) %>%
      slice_min(MostDangerousCountriesForWomen_WomenPeaceAndSecurityIndex_Score_2023, n = 5) %>%
      mutate(Safety = "Most Dangerous")
  ) %>%
  
  ungroup()
# Ausgabe der Ergebnisse:
top5_safe_dangerous %>%
  select(Continent, country, Safety, MostDangerousCountriesForWomen_WomenPeaceAndSecurityIndex_Score_2023) %>%
  arrange(Continent, Safety, desc(MostDangerousCountriesForWomen_WomenPeaceAndSecurityIndex_Score_2023)) %>% 
  print(n = Inf)



# Die Insgesamt gefährlichsten Länder ausgeben:
sorted_data <- data %>%
  arrange(MostDangerousCountriesForWomen_WomenPeaceAndSecurityIndex_Score_2023)
# Am gefährlichsten (die ersten 5 Länder)
most_dangerous <- head(sorted_data, 5)
# Am sichersten (die letzten 5 Länder)
safest <- tail(sorted_data, 5)
# Ausgabe der Ergebnisse
most_dangerous$country
safest$country


# Weltkarte laden:
world_map <- map_data("world")
head(world_map)
# Daten mit der Weltkarte zusammenführen 
merged_data <- left_join(world_map, data, by = c("region" = "country"))
# Visualisierung mit ggplot2
ggplot(data = merged_data) +
  geom_map(aes(map_id = region, fill = MostDangerousCountriesForWomen_WomenPeaceAndSecurityIndex_Score_2023),
           map = world_map) +
  expand_limits(x = world_map$long, y = world_map$lat) +
  scale_fill_gradient(low = "red", high = "green", name = "Gefährlichkeitsindex") +
  theme_void() +
  labs(title = "Weltkarte der gefährlichsten Länder für Frauen (Index 2023)",
       subtitle = "Je niedriger der Wert, desto gefährlicher für Frauen")



# Länder mit vollständigen Angaben (keine NA-Werte)
countries_with_complete_data <- data %>%
  filter(
    !is.na(MostDangerousCountriesForWomen_WomensDangerIndexWDI_TotalScore_2019) &
      !is.na(MostDangerousCountriesForWomen_WDIStreetSafety_2019) &
      !is.na(MostDangerousCountriesForWomen_WDIIntentionalHomicide_2019) &
      !is.na(MostDangerousCountriesForWomen_WDINonPartnerViolence_2019) &
      !is.na(MostDangerousCountriesForWomen_WDIIntimatePartnerViolence_2019) &
      !is.na(MostDangerousCountriesForWomen_WDILegalDiscrimination_2019) &
      !is.na(MostDangerousCountriesForWomen_WDIGlobalGenderGap_2019) &
      !is.na(MostDangerousCountriesForWomen_WDIGenderInequality_2019) &
      !is.na(MostDangerousCountriesForWomen_WDIAttitudesTowardViolence_2019)
  )
# Anzeigen der Länder mit vollständigen Angaben
countries_with_complete_data$country



# Top5 nach Kategorie
# Für jeden Index die Top 5 gefährlichsten Länder herausfiltern:
dangerous_countries_top5 <- list()
# 1. Frauen-Danger-Index (WDI)
dangerous_countries_top5$WomensDangerIndex <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WomensDangerIndexWDI_TotalScore_2019)) %>%
  slice_head(n = 5) %>%
  select("Frauen-Danger-Index" = country) 
# 2. Street Safety Index
dangerous_countries_top5$StreetSafety <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WDIStreetSafety_2019)) %>%
  slice_head(n = 5) %>%
  select("Street Safety Index" = country) 
# 3. Intentional Homicide Index
dangerous_countries_top5$IntentionalHomicide <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WDIIntentionalHomicide_2019)) %>%
  slice_head(n = 5) %>%
  select("Intentional Homicide Index" = country) 
# 4. Non-Partner Violence Index
dangerous_countries_top5$NonPartnerViolence <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WDINonPartnerViolence_2019)) %>%
  slice_head(n = 5) %>%
  select("Non-Partner Violence Index" = country) 
# 5. Intimate Partner Violence Index
dangerous_countries_top5$IntimatePartnerViolence <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WDIIntimatePartnerViolence_2019)) %>%
  slice_head(n = 5) %>%
  select("Intimate Partner Violence Index" = country) 
# 6. Legal Discrimination Index
dangerous_countries_top5$LegalDiscrimination <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WDILegalDiscrimination_2019)) %>%
  slice_head(n = 5) %>%
  select("Legal Discrimination Index" = country) 
# 7. Global Gender Gap Index
dangerous_countries_top5$GlobalGenderGap <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WDIGlobalGenderGap_2019)) %>%
  slice_head(n = 5) %>%
  select("Global Gender Gap Index" = country) 
# 8. Gender Inequality Index
dangerous_countries_top5$GenderInequality <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WDIGenderInequality_2019)) %>%
  slice_head(n = 5) %>%
  select("Gender Inequality Index" = country) 
# 9. Attitudes Toward Violence Index
dangerous_countries_top5$AttitudesTowardViolence <- countries_with_complete_data %>%
  arrange(desc(MostDangerousCountriesForWomen_WDIAttitudesTowardViolence_2019)) %>%
  slice_head(n = 5) %>%
  select("Attitudes Toward Violence Index" = country) 
# Anzeigen der Top 5 gefährlichsten Länder pro Index
dangerous_countries_top5




countries_with_complete_data$Continent <- countrycode(countries_with_complete_data$country, origin = "country.name", destination = "continent")
# Ausgabe Gefährlichkeit für Frauen nach Kontinent gruppiert:
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WomensDangerIndexWDI_TotalScore_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  # Punkte
  geom_text_repel(aes(label = country), size = 3) +  # Länder als Text hinzufügen, aber ohne Überlappung
  theme_minimal() + 
  labs(
    title = "Gefährlichkeit der Länder für Frauen (2019)",
    x = "Women Peace and Security Index 2019",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
# Straße:
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WDIStreetSafety_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  
  geom_text_repel(aes(label = country), size = 3) +
  theme_minimal() + 
  labs(
    title = "",
    x = "Gefährlichkeit auf den Straßen",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
# Verbrechensrate
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WDIIntentionalHomicide_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  
  geom_text_repel(aes(label = country), size = 3) +
  theme_minimal() + 
  labs(
    title = "",
    x = "Femizide",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
# Gewalt (nicht durch den Partner)
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WDINonPartnerViolence_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  
  geom_text_repel(aes(label = country), size = 3) +
  theme_minimal() + 
  labs(
    title = "",
    x = "Gewalt (nicht durch den Partner)",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
# Gewalt durch den Partner:
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WDIIntimatePartnerViolence_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  
  geom_text_repel(aes(label = country), size = 3) +
  theme_minimal() + 
  labs(
    title = "",
    x = "Gewalt (durch den Partner)",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
# Rechtliche Diskriminierung:
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WDILegalDiscrimination_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  
  geom_text_repel(aes(label = country), size = 3) +
  theme_minimal() + 
  labs(
    title = "",
    x = "Rechtliche Diskriminierung von Frauen durch Gesetze",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
# Gender Gap:
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WDIGlobalGenderGap_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  
  geom_text_repel(aes(label = country), size = 3) +
  theme_minimal() + 
  labs(
    title = "",
    x = "Global Gender Gap",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
# Gender Inequality:
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WDIGenderInequality_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  
  geom_text_repel(aes(label = country), size = 3) +
  theme_minimal() + 
  labs(
    title = "",
    x = "Gender Inequality Index",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
# Toleranz der Gewalt:
ggplot(countries_with_complete_data, aes(x = MostDangerousCountriesForWomen_WDIAttitudesTowardViolence_2019, y = Continent)) +
  geom_point(aes(color = Continent), size = 4) +  
  geom_text_repel(aes(label = country), size = 3) +
  theme_minimal() + 
  labs(
    title = "",
    x = "Toleranz der Gesellschaft gegenüber Gewalt gegen Frauen",
    y = "Kontinent"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )
















########################## Nächster Datensatz:

# Einlesen des CSV-Datensatzes
data <- read.csv("violence_data.csv")
head(data)
summary(data)
# Neue Spalte: Kontinent hinzufügen.
data$Continent <- countrycode(data$Country, origin = "country.name", destination = "continent")
head(data)
summary(data)


# Schritt 1: Nur relevante Spalten erhalten.
question_words <- data %>%
  select(Question, Value) 
# Schritt 2: Wörter werden gezählt und mit dem Wert gewichtet.
word_counts <- question_words %>%
  group_by(Question) %>%
  summarise(weighted_value = sum(Value, na.rm = TRUE)) %>%  # Summe der Values pro Wort
  arrange(desc(weighted_value))  # Sortiere nach gewichteter Häufigkeit
# Schritt 3: Ausgebe der Wörter.
wordcloud2(word_counts, size = 0.2, 
           backgroundColor = "white",  # Hintergrundfarbe
           rotateRatio = 0.5,  # Drehe die Wörter zufällig (nützlich bei langen Wörtern)
           shape = "circle",  
           minRotation = -pi/6, maxRotation = pi/6)  # Rotation der Wörter


# Umstrukturieren der Daten.
long_df <- demographics_df_sorted %>%
  gather(key = "Statistic", value = "Value", Median, Max, Min)
# Dot Plot mit Median, Max und Min für jede Antwort und Farbcodierung nach Frage (Question)
ggplot(long_df, aes(x = Response, y = Value, color = `Question`)) +
  geom_point(size = 4) +
  labs(title = "Minimale, Durchschnittliche und Höhste Gewalt an Frauen nach Kategorie", x = "", y = "Vorkommen von Gewalt") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_color_brewer(palette = "Set2")  # Optional: Setzt eine Farbpallette für die Kategorien







####################### Korrelation:

# Einlesen Datensätz (Gefährlichkeitsindex für Frauen siehe oben)
most_dangerous_countries_code <- read.csv("most_dangerous_countries_code.csv")
head(most_dangerous_countries_code)
summary(most_dangerous_countries_code)

# Einlesen des GDP-Datensatzes unter Berücksichtigung der Kommentare und der Struktur
GDP_data <- read.csv("GDP.csv", skip = 4)
head(GDP_data)
summary(GDP_data)
GDP_data <- GDP_data %>% 
  select(Country.Name, Country.Code, X2023)
colnames(GDP_data) <- c("Country", "Country.Code", "GDP")

# Einlesen des Gender Pay Gap-Datensatzes ohne Header
gender_pay_gap_code <- read.csv("Gender Pay Gap_code.csv")
head(gender_pay_gap_code)
summary(gender_pay_gap_code)

# Einlesen des Global Peace Index-Datensatzes
global_peace_index_code <- read.csv("Global Peace Index_code.csv", sep = ",")
head(global_peace_index_code)
summary(global_peace_index_code)


# HDI-Daten laden
hdi_data <- read.csv("HDI.csv")
hdi_data <- hdi_data %>%
  select(Entity, Code, Year, Human.Development.Index) %>%
  filter(Year <= 2022)  # Sicherstellen, dass wir nur vergangene Daten verwenden
colnames(hdi_data) <- c("Country", "Country.Code", "Year", "Human.Development.Index")
# Funktion zur Vorhersage des HDI für 2023 mit linearer Regression
predict_HDI <- function(df) {
  if(nrow(df) < 5) {
    return(NA)  # Falls zu wenige Datenpunkte vorhanden sind, keine Prognose erstellen
  }
  # Sicherstellen, dass Year und HDI numerische Werte sind
  df <- df %>% mutate(Year = as.numeric(Year), Human.Development.Index = as.numeric(Human.Development.Index))
  # Lineares Modell aufbauen: HDI als Funktion des Jahres
  model <- lm(Human.Development.Index ~ Year, data = df)
  # Vorhersage für 2023
  prediction <- predict(model, newdata = data.frame(Year = 2023))
  return(as.numeric(prediction))
}
# Vorhersage für jedes Land durchführen
hdi_forecast <- hdi_data %>%
  group_by(Country, Country.Code) %>%
  arrange(Year) %>%  # Sortierung nach Jahr
  summarise(Year = 2023, Human.Development.Index = predict_HDI(cur_data()), .groups = "drop")
# Zusammenfügen der ursprünglichen Daten mit der Vorhersage
hdi_data_extended <- bind_rows(hdi_data, hdi_forecast)
# Speichern der neuen Datei mit den Prognosedaten
write.csv(hdi_data_extended, "HDI_with_forecast.csv", row.names = FALSE)
# Jetzt nur die Daten von 2023 nutzen:
hdi_data <- hdi_forecast %>% 
  filter(Year == 2023)
hdi_data <- hdi_data %>% 
  select(Country, Country.Code, Human.Development.Index)
head(hdi_data)
summary(hdi_data)

homicide <- read_excel("homicide.xlsx", skip = 2)
head(homicide)
summary(homicide)
homicide <- homicide %>% 
  filter(Year == 2023, Age == "Total", Category == "Total", Sex == "Total",
         `Unit of measurement` == "Rate per 100,000 population", Indicator == "Victims of intentional homicide") %>% 
  select(Iso3_code, Country, VALUE)
colnames(homicide) <- c("Country.Code", "Country", "Homicide")
head(homicide)
summary(homicide)


# Einlesen des Human Capital Index-Datensatzes
hci_data <- read.csv("Human Capital Index.csv", na.strings = c("..", ""))
head(hci_data)
summary(hci_data)
hci_data <- hci_data %>% 
  filter(Series.Name == 'Human Capital Index (HCI) (scale 0-1)') %>% 
  select(Country.Name, Country.Code, X2020..YR2020.)
colnames(hci_data) <- c("Country", "Country.Code", "Human.Capital.Index")

# Einlesen des Global Innovation Index-Datensatzes
global_Innovation_index <- read.csv("global_Innovation_index.csv")
head(global_Innovation_index)
summary(global_Innovation_index)
colnames(global_Innovation_index) <- c("Country", "Global.Innovation.Index", "Country.Code")


# Einlesen des Literacy rate women.csv Datensatzes
literacy_data <- read.csv("Literacy rate women.csv", skip = 4)
head(literacy_data)
summary(literacy_data)
literacy_data <- literacy_data %>% 
  select(Country.Name, Country.Code, X2022)
colnames(literacy_data) <- c("Country", "Country.Code", "Literacy.rate")


# Einlesen des total-alcohol-consumption-per-capita-litres-of-pure-alcohol.csv Datensatzes
alcohol_consumption_data <- read.csv("total-alcohol-consumption-per-capita-litres-of-pure-alcohol.csv", stringsAsFactors = FALSE)
head(alcohol_consumption_data)
summary(alcohol_consumption_data)
alcohol_consumption_data <- alcohol_consumption_data %>% 
  select(Country, Country.Code, Alcohol.Consumption.per.Capita..per.Liter., Prevalence.of.Alcohol.Dependency..in.percent.)
colnames(alcohol_consumption_data) <- c("Country", "Country.Code", "Alcohol.consumption.per.capita", "Incidence.alcohol.dependence")

# Einlesen des Women Business and the Law Index Score Datensatzes
women_business_law_data <- read.csv("Women Business and the Law Index Score (scale 1-100).csv", stringsAsFactors = FALSE)
summary(women_business_law_data)
head(women_business_law_data)
women_business_law_data <- women_business_law_data %>% 
  filter(Year == 2023) %>% 
  select(Economy, Economy.Code, Women.Business.and.the.Law.Index.Score..scale.1.100.)
colnames(women_business_law_data) <- c("Country", "Country.Code", "Law.Index.Score")


# Einlesen des Inglehart-Welzel Cultural Clusters-Datensatzes
cultural_clusters <- read.csv("Inglehart-Welzel_Cultural_Clusters.csv")
head(cultural_clusters)
summary(cultural_clusters)
colnames(cultural_clusters) <- c("Country", "Country.Code", "Inglehart.Welzel.Cultural.Clusters")


# Daten zusammenführen, beginnend mit most_dangerous_countries
merged_data <- women_business_law_data %>%
  left_join(cultural_clusters, by = "Country.Code") %>%
  left_join(most_dangerous_countries_code, by = "Country.Code") %>%
  left_join(gender_pay_gap_code, by = "Country.Code") %>%
  left_join(global_peace_index_code, by = "Country.Code") %>%
  left_join(homicide, by = "Country.Code") %>%
  left_join(hci_data, by = "Country.Code") %>%
  left_join(literacy_data, by = "Country.Code") %>%
  left_join(GDP_data, by = "Country.Code") %>% 
  left_join(hdi_data, by = "Country.Code") %>%
  left_join(alcohol_consumption_data, by = "Country.Code") %>% 
  left_join(global_Innovation_index, by = "Country.Code")

# Anzeigen der ersten Zeilen des zusammengeführten Datensatzes
head(merged_data)
write.table(merged_data, "merged_data.csv", sep = ";", row.names = FALSE, col.names = TRUE)

numeric_data <- merged_data %>% 
  select_if(is.numeric)
head(numeric_data)
summary(numeric_data)

# Erste Veranschaulichung der Korrelation:
pairs(numeric_data)


# Korrelationen des HDIs berechnen:
hdi_data_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Human.Development.Index) %>% 
  na.omit() 
## Ausgabe Korrelationskoeffinzienz:
cor(hdi_data_corr$Dangerous.Women.Index, hdi_data_corr$Human.Development.Index, method = "spearman")
# GDP
gdp_corr <- merged_data %>% 
  select(Dangerous.Women.Index, GDP) %>% 
  na.omit() 
cor(gdp_corr$Dangerous.Women.Index, gdp_corr$GDP, method = "spearman")
# Gender.Pay.Gap
gender_pay_gap_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Gender.Pay.Gap) %>% 
  na.omit() 
cor(gender_pay_gap_corr$Dangerous.Women.Index, gender_pay_gap_corr$Gender.Pay.Gap, method = "spearman")
# Global.Peace.Index
global_peace_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Global.Peace.Index) %>% 
  na.omit() 
cor(global_peace_corr$Dangerous.Women.Index, global_peace_corr$Global.Peace.Index, method = "spearman")
# Homicide
homicide_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Homicide) %>% 
  na.omit() 
cor(homicide_corr$Dangerous.Women.Index, homicide_corr$Homicide, method = "spearman")
global_Innovation_index_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Global.Innovation.Index) %>% 
  na.omit() 
cor(global_Innovation_index_corr$Dangerous.Women.Index, global_Innovation_index_corr$Global.Innovation.Index, method = "spearman")
# Human.Capital.Index
human_capital_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Human.Capital.Index) %>% 
  na.omit() 
cor(human_capital_corr$Dangerous.Women.Index, human_capital_corr$Human.Capital.Index, method = "spearman")
# Literacy.rate
literacy_rate_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Literacy.rate) %>% 
  na.omit() 
literacy_rate_corr
cor(literacy_rate_corr$Dangerous.Women.Index, literacy_rate_corr$Literacy.rate, method = "spearman")
# Law.Index.Score
law_index_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Law.Index.Score) %>% 
  na.omit() 
cor(law_index_corr$Dangerous.Women.Index, law_index_corr$Law.Index.Score, method = "spearman")
# Alcohol.dependence
alcohol_consumption_dep_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Incidence.alcohol.dependence) %>% 
  na.omit() 
cor(alcohol_consumption_dep_corr$Dangerous.Women.Index, alcohol_consumption_dep_corr$Incidence.alcohol.dependence, method = "spearman")
# Alcohol.consumption.per.capita.
alcohol_consumption_corr <- merged_data %>% 
  select(Dangerous.Women.Index, Alcohol.consumption.per.capita) %>% 
  na.omit() 
cor(alcohol_consumption_corr$Dangerous.Women.Index, alcohol_consumption_corr$Alcohol.consumption.per.capita, method = "spearman")


# Berechnung der Ausreißer (z-Scores) für Dangerous.Women.Index und Homicide
std_dev_dangerous_women <- sd(homicide_corr$Dangerous.Women.Index)
std_dev_homicide <- sd(homicide_corr$Homicide)
homicide_corr$std_dev_dangerous_women <- abs(homicide_corr$Dangerous.Women.Index - mean(homicide_corr$Dangerous.Women.Index)) / std_dev_dangerous_women
homicide_corr$std_dev_homicide <- abs(homicide_corr$Homicide - mean(homicide_corr$Homicide)) / std_dev_homicide
# Definiere Ausreißer (z-Score > 1 für beide Variablen)
outliers <- homicide_corr$std_dev_dangerous_women > 1 & homicide_corr$std_dev_homicide > 1
# Streudiagramm erstellen, wobei Ausreißer eine andere Farbe erhalten
plot(homicide_corr$Dangerous.Women.Index, homicide_corr$Homicide,
     xlab = "Gefährlichkeitsindex", ylab = "Verbrechensrate", 
     main = "Streudiagramm: Gefährlichkeitsindex vs. Verbrechensrate", 
     col = ifelse(outliers, "red", "#8DA0CB"),  # Ausreißer in rot, der Rest in blau
     pch = 19)
# Hinzufügen einer Legende:
legend("topright", legend = c("Normal", "Ausreißer"), 
       col = c("#8DA0CB", "red"), pch = 19)
# Weitere Berechnungen zur Ermittlung der Ausreißer
# Berechnet die Standardabweichung für jede Variable nach Land
homicide_corr_country <- merged_data %>% 
  select(Country.x, Dangerous.Women.Index, Homicide) %>% 
  na.omit() 
std_dev_dangerous_women <- sd(homicide_corr_country$Dangerous.Women.Index)
std_dev_homicide <- sd(homicide_corr_country$Homicide)
# Hinzufügen einer weiteren Spalte für die Standardabweichung.
homicide_corr_country$std_dev_dangerous_women <- abs(homicide_corr_country$Dangerous.Women.Index - mean(homicide_corr_country$Dangerous.Women.Index)) / std_dev_dangerous_women
homicide_corr_country$std_dev_homicide <- abs(homicide_corr_country$Homicide - mean(homicide_corr_country$Homicide)) / std_dev_homicide
# Erneut werden die Länder herausgefiltert, wo der Z-Score > 1 beträgt.
extreme_spread <- homicide_corr_country[homicide_corr_country$std_dev_dangerous_women > 1 & homicide_corr_country$std_dev_homicide > 1, ]
# Ausgabe der Daten von den Ausreißern.
print(extreme_spread)
cleaned_data_homocide_c <- homicide_corr_country %>%
  filter(std_dev_dangerous_women <= 1 & std_dev_homicide <= 1)
# Berechnung der Korrelation nach der Bereinigung.
correlation <- cor(cleaned_data_homocide_c$Dangerous.Women.Index, cleaned_data_homocide_c$Homicide, method = "spearman")
# Ausgabe der Korrelation nach entfernen der Ausreißer:
print(paste("Spearman-Korrelation nach Entfernen der Ausreißer:", correlation))

# Berechnung und Speicherung der Korrelationswerte in einem DataFrame
correlations <- data.frame(
  Variable = c("Human.Development.Index", "GDP", "Gender.Pay.Gap", "Global.Peace.Index", 
               "Homicide", "Human.Capital.Index", "Literacy.rate",
               "Law.Index.Score", "Alcohol.consumption.per.capita", "Alcohol.dependence", "Global.Innovation.Index"),
  Spearman_Correlation = c(
    cor(hdi_data_corr$Dangerous.Women.Index, hdi_data_corr$Human.Development.Index, method = "spearman"),
    cor(gdp_corr$Dangerous.Women.Index, gdp_corr$GDP, method = "spearman"),
    cor(gender_pay_gap_corr$Dangerous.Women.Index, gender_pay_gap_corr$Gender.Pay.Gap, method = "spearman"),
    cor(global_peace_corr$Dangerous.Women.Index, global_peace_corr$Global.Peace.Index, method = "spearman"),
    cor(homicide_corr$Dangerous.Women.Index, homicide_corr$Homicide, method = "spearman"),
    cor(human_capital_corr$Dangerous.Women.Index, human_capital_corr$Human.Capital.Index, method = "spearman"),
    cor(literacy_rate_corr$Dangerous.Women.Index, literacy_rate_corr$Literacy.rate, method = "spearman"),
    cor(law_index_corr$Dangerous.Women.Index, law_index_corr$Law.Index.Score, method = "spearman"),
    cor(alcohol_consumption_corr$Dangerous.Women.Index, alcohol_consumption_corr$Alcohol.consumption.per.capita, method = "spearman"),
    cor(alcohol_consumption_dep_corr$Dangerous.Women.Index, alcohol_consumption_dep_corr$Incidence.alcohol.dependence, method = "spearman"),
    cor(global_Innovation_index_corr$Dangerous.Women.Index, global_Innovation_index_corr$Global.Innovation.Index, method = "spearman")
  )
)
# Ausgabe der Korrelationen
print(correlations)
# Die ausgerechneten Korrelationen werden nun visuell dargesetellt.
ggplot(correlations, aes(x = reorder(Variable, Spearman_Correlation), y = Spearman_Correlation)) +
  geom_bar(stat = "identity", fill = "#8DA0CB", color = "black") +
  geom_text(aes(label = round(Spearman_Correlation, 2)), 
            vjust = 0.5, hjust = -0.2, color = "black", size = 3.5) +  # Fügt die Werte hinzu
  coord_flip() +  # Dreht die Achsen für bessere Lesbarkeit
  labs(title = "Korrelationen zwischen Gefährlichkeitsindex und anderen Faktoren",
       x = "Faktor",
       y = "Korrelationskoeffizient") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))   # Dreht die Achsenbeschriftung
# Gleicher Graph nur als PDF (Korrelation-Plot).
pdf("korrelationen_plot.pdf", width = 10, height = 6) 
# ggplot erstellen
ggplot(correlations, aes(x = reorder(Variable, Spearman_Correlation), y = Spearman_Correlation)) +
  geom_bar(stat = "identity", fill = "#8DA0CB", color = "black") +
  geom_text(aes(label = round(Spearman_Correlation, 2)), 
            vjust = 0.5, hjust = -0.2, color = "black", size = 3.5) +  # Fügt die Werte hinzu
  coord_flip() +  # Dreht die Achsen für bessere Lesbarkeit
  labs(title = "Korrelationen zwischen Gefährlichkeitsindex und anderen Faktoren",
       x = "Faktor",
       y = "Korrelationskoeffizient") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Dreht die Achsenbeschriftung
# PDF-Ausgabe beenden
dev.off() 

# Nun wird das Kluturcluster betrachtet:
ingel <- merged_data %>% 
  select(Dangerous.Women.Index, Inglehart.Welzel.Cultural.Clusters)
head(ingel)
ingel_clean <- ingel %>% drop_na()
## Anzeige der Werte für das Kulturcluster:
ingel_clean %>% 
  group_by(Inglehart.Welzel.Cultural.Clusters) %>% 
  summarise(
    Mean_Index = mean(Dangerous.Women.Index, na.rm = TRUE),
    Median_Index = median(Dangerous.Women.Index, na.rm = TRUE),
    SD_Index = sd(Dangerous.Women.Index, na.rm = TRUE),
    Count = n()
  )


# Anzeige der Korrelation des Kulturclusters
anova_result <- aov(Dangerous.Women.Index ~ Inglehart.Welzel.Cultural.Clusters, data = ingel_clean)
summary(anova_result)

# Grafische Anzeige des Kulturcluster:
ggplot(ingel_clean, aes(x = Inglehart.Welzel.Cultural.Clusters, y = Dangerous.Women.Index)) +
  geom_boxplot(aes(fill = Inglehart.Welzel.Cultural.Clusters)) +
  theme_minimal() +
  labs(title = "Gefährlichkeitsindex nach Kulturcluster",
       x = "Kulturcluster",
       y = "Dangerous Women Index") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 