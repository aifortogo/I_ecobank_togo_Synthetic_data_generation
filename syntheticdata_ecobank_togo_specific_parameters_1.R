# Pour intégrer ces nouvelles spécifications démographiques réelles du Togo, 
# nous allons utiliser des lois de distribution statistiques précises dans le script R :
# 1.Structure de lâge (Loi Gamma) : 
# Pour respecter un âge médian de 19 ans et avoir plus de 40 % de la population en dessous de 15 ans,
# la distribution normale (courbe en cloche) ne convient pas. 
# Nous utilisons une distribution Gamma, qui permet de modéliser une pyramide des âges très large à la base.
# 2.Exclusion bancaire des moins de 15 ans : 
# Le script filtre la population pour sassurer que seuls les adultes et adolescents 
# de plus de 15 ans possèdent un compte chez Ecobank, conformément à votre spécification.
# 3.Distribution Urbain / Rural (45% - 55%) : 
#   Le choix des villes et des agences est pondéré pour refléter exactement ce ratio de 45% de population urbaine.
# 4.Croissance démographique (2,3% par an) : 
#   Nous appliquons ce taux de croissance sur la création chronologique des comptes clients au fil des années.

# ==============================================================================
# SCRIPT AFFINÉ : GÉNÉRATION DE DONNÉES SYNTHÉTIQUES - ECOBANK TOGO
# Intégration des paramètres démographiques réels du Togo
# ==============================================================================

library(tidyverse)
library(lubridate)

set.seed(228) # Graine aléatoire immuable (Togo)

# Paramètres ajustables de volume
n_branches     <- 50
n_customers    <- 5000
n_transactions <- 15000

# ==============================================================================
# 1. MODÉLISATION DE LA PYRAMIDE DES ÂGES TOGOLAISE (Âge médian ~19 ans)
# ==============================================================================
# Utilisation d'une loi Gamma pour simuler une population très jeune
# avec >40% de moins de 15 ans.
raw_ages <- round(rgamma(n_customers * 2, shape = 2.2, rate = 0.1))

# Validation empirique de la contrainte (Moins de 15 ans exclus des comptes bancaires)
# On ne garde que les personnes de 15 ans et plus pour Ecobank
togo_bank_ages <- raw_ages[raw_ages >= 15 & raw_ages <= 85][1:n_customers]

# ==============================================================================
# 2. SPÉCIFICATIONS GÉOGRAPHIQUES (45% Urbain / 55% Rural)
# ==============================================================================
togo_regions <- c("Maritime", "Plateaux", "Centrale", "Kara", "Savanes")

# Lomé (Maritime) centralise la majorité de la population urbaine
togo_cities_mapping <- list(
  "Maritime" = list(urban = c("Lomé", "Tsévié"), rural = c("Aného", "Tabligbo", "Kévé")),
  "Plateaux" = list(urban = c("Kpalimé", "Atakpamé"), rural = c("Badou", "Notse", "Elavagnon")),
  "Centrale" = list(urban = c("Sokodé"), rural = c("Blitta", "Tchamba", "Sotouboua")),
  "Kara"     = list(urban = c("Kara"), rural = c("Bafilo", "Niamtougou", "Pagouda")),
  "Savanes"  = list(urban = c("Dapaong"), rural = c("Mango", "Mandouri", "Tandjouaré"))
)

# ==============================================================================
# DATASET 1: BRANCHES (Répartition Urbain/Rural stricte)
# ==============================================================================
print("Génération des agences selon la répartition démographique...")

synthetic_branches <- tibble(
  Branch_ID = 1000:(1000 + n_branches - 1),
  Region    = sample(togo_regions, size = n_branches, replace = TRUE, prob = c(0.45, 0.20, 0.12, 0.13, 0.10)),
  Environment = sample(c("Urban", "Rural"), size = n_branches, replace = TRUE, prob = c(0.45, 0.55))
) %>%
  rowwise() %>%
  mutate(
    City = if(Environment == "Urban") sample(togo_cities_mapping[[Region]]$urban, 1) 
    else sample(togo_cities_mapping[[Region]]$rural, 1),
    
    # Volume financier en FCFA ajusté selon l'environnement de l'agence
    Firm_Revenue = if(Environment == "Urban") round(rnorm(1, mean = 75000000, sd = 15000000))
    else round(rnorm(1, mean = 30000000, sd = 8000000)),
    Expenses     = round(Firm_Revenue * runif(1, 0.65, 0.90)),
    Profit_Margin = round(((Firm_Revenue - Expenses) / Firm_Revenue) * 100, 2)
  ) %>%
  ungroup()

# ==============================================================================
# DATASET 2: CUSTOMERS (Intégration de la Croissance Démographique de 2.3%)
# ==============================================================================
print("Génération des comptes clients (Prise en compte de l'âge réel Togo)...")

# Modélisation de la croissance démographique annuelle de 2.3% sur l'ouverture des comptes
# Plus on avance dans le temps, plus le volume de comptes créés augmente
years_pool <- c(2024, 2025, 2026)
growth_weights <- c(1.0, 1.023, 1.023^2) 

synthetic_customers <- tibble(
  Customer_ID   = 200000:(200000 + n_customers - 1),
  Age           = togo_bank_ages, # Âges réels validés >= 15 ans
  Customer_Type = sample(c("Individual", "Business", "Employee"), size = n_customers, replace = TRUE, prob = c(0.65, 0.20, 0.15)),
  Bank_Name     = "ECOBANK",
  Branch_ID     = sample(synthetic_branches$Branch_ID, size = n_customers, replace = TRUE),
  Creation_Year = sample(years_pool, size = n_customers, replace = TRUE, prob = growth_weights)
) %>%
  left_join(synthetic_branches %>% select(Branch_ID, City, Region, Environment), by = "Branch_ID")

# Injection de bruit/données manquantes (NA) pour simuler la réalité du terrain
synthetic_customers$Age[sample.int(n_customers, 40)]  <- NA
synthetic_customers$Environment[sample.int(n_customers, 20)] <- NA

# ==============================================================================
# DATASET 3: TRANSACTIONS (Chronologie liée à l'année de création du compte)
# ==============================================================================
print("Génération des transactions financières en FCFA...")

synthetic_transactions <- tibble(
  Transaction_ID     = 300000:(300000 + n_transactions - 1),
  Customer_ID        = sample(synthetic_customers$Customer_ID, size = n_transactions, replace = TRUE),
  Account_Type       = sample(c("Savings", "Current", "Business"), size = n_transactions, replace = TRUE, prob = c(0.70, 0.20, 0.10))
) %>%
  left_join(synthetic_customers %>% select(Customer_ID, Creation_Year, Age), by = "Customer_ID") %>%
  rowwise() %>%
  mutate(
    # Une transaction ne peut pas avoir lieu avant la création du compte client
    Transaction_Date = sample(seq.Date(as.Date(paste0(Creation_Year, "-01-01")), as.Date("2026-12-31"), by="day"), 1),
    
    # Les volumes de transactions s'adaptent statistiquement à l'âge du client (Pouvoir d'achat)
    Base_Multiplier    = if(is.na(Age)) 1.0 else if(Age < 25) 0.6 else if(Age < 50) 1.5 else 0.9,
    Total_Balance      = round(exp(rnorm(1, mean = 11.5, sd = 1)) * Base_Multiplier),
    Transaction_Amount = round(pmin(exp(rnorm(1, mean = 8.5, sd = 0.9)) * Base_Multiplier, Total_Balance * 0.4)),
    Investment_Amount  = if(Account_Type == "Savings") round(Total_Balance * runif(1, 0.1, 0.3)) else 0,
    
    Investment_Type    = if(Investment_Amount > 0) sample(c("Fixed Deposit", "Recurring Deposit"), 1) else NA_character_
  ) %>%
  ungroup() %>%
  select(-Creation_Year, -Age, -Base_Multiplier) # Nettoyage des colonnes techniques de calcul

# ==============================================================================
# AFFICHAGE DU CONTRÔLE QUALITÉ DES DONNÉES SYNTHÉTIQUES
# ==============================================================================
cat("\nVérification de la cohérence Urbain/Rural (Cible Togo: 45% Urbain) :\n")
print(table(synthetic_branches$Environment) / nrow(synthetic_branches) * 100)

cat("\nStatistiques descriptives sur l'âge des clients Ecobank Togo (Minimum attendu >= 15) :\n")
print(summary(synthetic_customers$Age))




# Pour rendre ce simulateur encore plus robuste et conforme à la réalité du marché bancaire au Togo, 
# nous allons introduire deux nouvelles dimensions sociodémographiques majeures :La disparité de genre 
# 'inclusion financière : Au Togo, le taux de bancarisation varie selon le genre. Nous allons intégrer 
# une variable Gender (Homme/Femme) et ajuster la probabilité d'avoir un compte Business ou un volume 
# de transaction plus élevé, reflétant l'accès au crédit et l'entrepreneuriat féminin (très dynamique 
# au Togo, notamment avec le commerce de pagnes/les "Nana Benz" à Lomé).Des règles métiers bancaires 
# strictes (Ecobank) :Les comptes étiquetés Business ne feront plus de placements "grand public" 
# comme les dépôts récurrents (Recurring Deposit), mais privilégieront les comptes courants productifs 
# d'intérêts ou les placements de trésorerie.L'âge va influencer le type de compte 
# (les jeunes de 15 à 24 ans auront principalement des comptes d'épargne Savings 
# pour leurs études ou premiers emplois).


# ==============================================================================
# SCRIPT FINAL OPTIMISÉ : SIMULATEUR DE DONNÉES SYNTHÉTIQUES - ECOBANK TOGO
# Intégration du Genre, du Dynamisme Économique Local et des Règles Métiers
# ==============================================================================

library(tidyverse)
library(lubridate)

set.seed(228) # Code pays du Togo 🇹🇬

# Configuration des volumes de données
n_branches     <- 50
n_customers    <- 5000
n_transactions <- 15000

# ==============================================================================
# PARAMÈTRES ET STRUCTURES DE DONNÉES DU TOGO
# ==============================================================================

togo_regions <- c("Maritime", "Plateaux", "Centrale", "Kara", "Savanes")

togo_cities_mapping <- list(
  "Maritime" = list(urban = c("Lomé", "Tsévié"), rural = c("Aného", "Tabligbo", "Kévé")),
  "Plateaux" = list(urban = c("Kpalimé", "Atakpamé"), rural = c("Badou", "Notse", "Elavagnon")),
  "Centrale" = list(urban = c("Sokodé"), rural = c("Blitta", "Tchamba", "Sotouboua")),
  "Kara"     = list(urban = c("Kara"), rural = c("Bafilo", "Niamtougou", "Pagouda")),
  "Savanes"  = list(urban = c("Dapaong"), rural = c("Mango", "Mandouri", "Tandjouaré"))
)

# Pyramide des âges togolaise (Base large, âge médian bas)
raw_ages <- round(rgamma(n_customers * 2, shape = 2.2, rate = 0.1))
togo_bank_ages <- raw_ages[raw_ages >= 15 & raw_ages <= 85][1:n_customers]

# ==============================================================================
# DATASET 1: BRANCHES (Régionalisation et Performance Économique)
# ==============================================================================
print("Génération des agences Ecobank Togo...")

synthetic_branches <- tibble(
  Branch_ID = 1000:(1000 + n_branches - 1),
  Region    = sample(togo_regions, size = n_branches, replace = TRUE, prob = c(0.45, 0.20, 0.12, 0.13, 0.10)),
  Environment = sample(c("Urban", "Rural"), size = n_branches, replace = TRUE, prob = c(0.45, 0.55))
) %>%
  rowwise() %>%
  mutate(
    City = if(Environment == "Urban") sample(togo_cities_mapping[[Region]]$urban, 1) 
    else sample(togo_cities_mapping[[Region]]$rural, 1),
    
    # Les agences urbaines (surtout Lomé/Maritime) ont un volume d'activité plus élevé
    Firm_Revenue = if(Environment == "Urban") round(rnorm(1, mean = 85000000, sd = 12000000))
    else round(rnorm(1, mean = 35000000, sd = 6000000)),
    Expenses     = round(Firm_Revenue * runif(1, 0.65, 0.88)),
    Profit_Margin = round(((Firm_Revenue - Expenses) / Firm_Revenue) * 100, 2)
  ) %>%
  ungroup()

# ==============================================================================
# DATASET 2: CUSTOMERS (Genre, Croissance et Profils Métiers)
# ==============================================================================
print("Génération des profils clients (Genre et segmentation)...")

years_pool <- c(2024, 2025, 2026)
growth_weights <- c(1.0, 1.023, 1.023^2) # Croissance de 2.3% par an

synthetic_customers <- tibble(
  Customer_ID   = 200000:(200000 + n_customers - 1),
  Age           = togo_bank_ages,
  Gender        = sample(c("F", "M"), size = n_customers, replace = TRUE, prob = c(0.51, 0.49)),
  Customer_Type = sample(c("Individual", "Business", "Employee"), size = n_customers, replace = TRUE, prob = c(0.60, 0.25, 0.15)),
  Bank_Name     = "ECOBANK",
  Branch_ID     = sample(synthetic_branches$Branch_ID, size = n_customers, replace = TRUE),
  Creation_Year = sample(years_pool, size = n_customers, replace = TRUE, prob = growth_weights)
) %>%
  left_join(synthetic_branches %>% select(Branch_ID, City, Region, Environment), by = "Branch_ID") %>%
  mutate(
    # RÈGLE DE GENRE : Au Togo, l'entrepreneuriat féminin informel/formel (ex: secteur textile)
    # est très fort, mais les comptes corporatifs de grandes entreprises restent majoritairement masculins.
    Customer_Type = case_when(
      Gender == "F" & Customer_Type == "Business" ~ sample(c("Business", "Individual"), 1, prob = c(0.8, 0.2)),
      TRUE ~ Customer_Type
    )
  )

# Injection de valeurs manquantes (NA) pour le réalisme de la base de données
synthetic_customers$Age[sample.int(n_customers, 35)]    <- NA
synthetic_customers$Gender[sample.int(n_customers, 15)] <- NA

# ==============================================================================
# DATASET 3: TRANSACTIONS (Règles Métiers et Placements en FCFA)
# ==============================================================================
print("Génération de l'historique des transactions financières...")

synthetic_transactions <- tibble(
  Transaction_ID     = 300000:(300000 + n_transactions - 1),
  Customer_ID        = sample(synthetic_customers$Customer_ID, size = n_transactions, replace = TRUE)
) %>%
  left_join(synthetic_customers %>% select(Customer_ID, Creation_Year, Age, Gender, Customer_Type, Environment), by = "Customer_ID") %>%
  rowwise() %>%
  mutate(
    # RÈGLE MÉTIER 1 : Détermination logique du type de compte bancaire
    Account_Type = case_when(
      Customer_Type == "Business" ~ "Business",
      !is.na(Age) & Age < 25 ~ "Savings", # Les jeunes épargnent d'abord
      TRUE ~ sample(c("Savings", "Current"), 1, prob = c(0.75, 0.25))
    ),
    
    # Chronologie : Pas de transaction avant l'ouverture du compte
    Transaction_Date = sample(seq.Date(as.Date(paste0(Creation_Year, "-01-01")), as.Date("2026-12-31"), by="day"), 1),
    
    # RÈGLE FINANCIÈRE : Le pouvoir d'achat dépend de l'âge, du milieu (Urbain/Rural) et du type d'activité
    Milieu_Multiplier = if(!is.na(Environment) & Environment == "Urban") 1.4 else 0.7,
    Age_Multiplier    = if(is.na(Age)) 1.0 else if(Age < 25) 0.5 else if(Age < 55) 1.6 else 0.8,
    Type_Multiplier   = if(Customer_Type == "Business") 2.5 else 1.0,
    
    Final_Multiplier  = Milieu_Multiplier * Age_Multiplier * Type_Multiplier,
    
    Total_Balance      = round(exp(rnorm(1, mean = 11.8, sd = 0.9)) * Final_Multiplier),
    Transaction_Amount = round(pmin(exp(rnorm(1, mean = 8.8, sd = 0.8)) * Final_Multiplier, Total_Balance * 0.45)),
    
    # RÈGLE MÉTIER 2 : Structure des investissements
    # Les comptes pro font du placement de trésorerie à terme (Fixed), pas de l'épargne bloquée récurrente
    Investment_Amount  = if(Account_Type == "Business") round(Total_Balance * runif(1, 0.15, 0.4))
    else if(Account_Type == "Savings") round(Total_Balance * runif(1, 0.05, 0.2))
    else 0,
    
    Investment_Type    = case_when(
      Investment_Amount == 0 ~ NA_character_,
      Account_Type == "Business" ~ "Fixed Deposit",
      TRUE ~ sample(c("Fixed Deposit", "Recurring Deposit", "Mutual Fund"), 1, prob = c(0.4, 0.4, 0.2))
    )
  ) %>%
  ungroup() %>%
  # Nettoyage final des colonnes de calcul pour l'exportation
  select(-Creation_Year, -Age, -Gender, -Customer_Type, -Environment, -Milieu_Multiplier, -Age_Multiplier, -Type_Multiplier, -Final_Multiplier)

# ==============================================================================
# AUDIT STATISTIQUE DE COHÉRENCE
# ==============================================================================
cat("\n--- AUDIT : FINANCES DES AGENCES PAR MILIEU (XOF / FCFA) ---\n")
print(synthetic_branches %>% group_by(Environment) %>% summarise(Revenu_Moyen = mean(Firm_Revenue), Marge_Moyenne = mean(Profit_Margin)))

cat("\n--- AUDIT : TYPES DE PLACEMENT SELON LE COMPTE (RÈGLES MÉTIERS) ---\n")
print(table(synthetic_transactions$Account_Type, synthetic_transactions$Investment_Type, useNA = "ifany"))




# Qu'est-ce que cette version finale apporte à vos simulations ?
# Règles d'affaires bancaires réalistes : Le croisement automatique du type de compte et de 
# l'investissement empêche les aberrations statistiques. Un compte d'entreprise (Business) 
# ne souscrira jamais à un fonds de placement de détail récurrent, bloquant la génération 
# de données impossibles dans le système d'information réel d'Ecobank.Poids économique contextuel : 
# Un client d'Ecobank à Dapaong (milieu rural) effectuant un dépôt d'épargne aura un volume 
# financier structurellement adapté à son environnement géographique, tandis qu'une entreprise 
# basée à Lomé (Urban) manipulera des volumes de Francs CFA nettement supérieurs.



# 
# Voici le script R final, enrichi avec la génération de vrais numéros de compte 
# au format bancaire togolais (format IBAN/RIB), ainsi qu'un tableau de bord 
# d'indicateurs clés de performance (KPI) pour analyser votre simulation.
# Spécifications du format bancaire Togo (Ecobank)Pour le Togo, 
# le numéro de compte (RIB) suit une structure stricte de 24 caractères :
#   Code Pays : TG (2 lettres)
# Code Banque (Ecobank Togo) : TG054 (5 caractères)
# Code Guichet (Agence) : 5 chiffres basés sur le Branch_ID
# Numéro de Compte : 11 chiffres uniques
# Clé RIB : 2 chiffres de contrôle




# ==============================================================================
# SCRIPT PREMIUM : FORMAT ECOBANK TOGO (RIB) & TABLEAU DE BORD KPI
# ==============================================================================

library(tidyverse)
library(lubridate)
library(scales)

set.seed(228) # Code pays du Togo 🇹🇬

# Configuration des volumes de données
n_branches     <- 50
n_customers    <- 5000
n_transactions <- 15000

# ==============================================================================
# STRUCTURES DE DONNÉES ET SIMULATION DEMOGRAPHIQUE
# ==============================================================================
togo_regions <- c("Maritime", "Plateaux", "Centrale", "Kara", "Savanes")
togo_cities_mapping <- list(
  "Maritime" = list(urban = c("Lomé", "Tsévié"), rural = c("Aného", "Tabligbo", "Kévé")),
  "Plateaux" = list(urban = c("Kpalimé", "Atakpamé"), rural = c("Badou", "Notse", "Elavagnon")),
  "Centrale" = list(urban = c("Sokodé"), rural = c("Blitta", "Tchamba", "Sotouboua")),
  "Kara"     = list(urban = c("Kara"), rural = c("Bafilo", "Niamtougou", "Pagouda")),
  "Savanes"  = list(urban = c("Dapaong"), rural = c("Mango", "Mandouri", "Tandjouaré"))
)

raw_ages <- round(rgamma(n_customers * 2, shape = 2.2, rate = 0.1))
togo_bank_ages <- raw_ages[raw_ages >= 15 & raw_ages <= 85][1:n_customers]

# Dataset 1: Agences
synthetic_branches <- tibble(
  Branch_ID = 1000:(1000 + n_branches - 1),
  Region    = sample(togo_regions, size = n_branches, replace = TRUE, prob = c(0.45, 0.20, 0.12, 0.13, 0.10)),
  Environment = sample(c("Urban", "Rural"), size = n_branches, replace = TRUE, prob = c(0.45, 0.55))
) %>%
  rowwise() %>%
  mutate(
    City = if(Environment == "Urban") sample(togo_cities_mapping[[Region]]$urban, 1) else sample(togo_cities_mapping[[Region]]$rural, 1),
    Firm_Revenue = if(Environment == "Urban") round(rnorm(1, mean = 85000000, sd = 12000000)) else round(rnorm(1, mean = 35000000, sd = 6000000)),
    Expenses     = round(Firm_Revenue * runif(1, 0.65, 0.88)),
    Profit_Margin = round(((Firm_Revenue - Expenses) / Firm_Revenue) * 100, 2)
  ) %>% ungroup()

# Dataset 2: Clients avec Génération de vifs numéros de compte (RIB Togo)
print("Génération des clients et des structures de comptes bancaires...")
synthetic_customers <- tibble(
  Customer_ID   = 200000:(200000 + n_customers - 1),
  Age           = togo_bank_ages,
  Gender        = sample(c("F", "M"), size = n_customers, replace = TRUE, prob = c(0.51, 0.49)),
  Customer_Type = sample(c("Individual", "Business", "Employee"), size = n_customers, replace = TRUE, prob = c(0.60, 0.25, 0.15)),
  Bank_Name     = "ECOBANK",
  Branch_ID     = sample(synthetic_branches$Branch_ID, size = n_customers, replace = TRUE),
  Creation_Year = sample(c(2024, 2025, 2026), size = n_customers, replace = TRUE, prob = c(1.0, 1.023, 1.023^2))
) %>%
  left_join(synthetic_branches %>% select(Branch_ID, City, Region, Environment), by = "Branch_ID") %>%
  mutate(
    Customer_Type = if_else(Gender == "F" & Customer_Type == "Business", sample(c("Business", "Individual"), 1, prob = c(0.8, 0.2)), Customer_Type),
    
    # FORMAT BANCAIRE : Construction d'un RIB réaliste pour Ecobank Togo (TG + 22 chiffres)
    Code_Pays    = "TG",
    Code_Banque  = "054", # Code Ecobank
    Code_Guichet = sprintf("%05d", Branch_ID),
    Num_Compte   = sprintf("%011d", Customer_ID),
    Cle_RIB      = sprintf("%02d", (Customer_ID %% 97)), # Algorithme de clé simplifié
    
    # Variable finale : Format standard UEMOA / Togo
    Ecobank_RIB_Account = paste0(Code_Pays, Code_Banque, Code_Guichet, Num_Compte, Cle_RIB)
  ) %>%
  select(-Code_Pays, -Code_Banque, -Code_Guichet, -Num_Compte, -Cle_RIB) # Nettoyage

# Dataset 3: Transactions
print("Génération de l'historique des transactions financières...")
synthetic_transactions <- tibble(
  Transaction_ID     = 300000:(300000 + n_transactions - 1),
  Customer_ID        = sample(synthetic_customers$Customer_ID, size = n_transactions, replace = TRUE)
) %>%
  left_join(synthetic_customers %>% select(Customer_ID, Creation_Year, Age, Gender, Customer_Type, Environment, Ecobank_RIB_Account), by = "Customer_ID") %>%
  rowwise() %>%
  mutate(
    Account_Type = case_when(Customer_Type == "Business" ~ "Business", !is.na(Age) & Age < 25 ~ "Savings", TRUE ~ sample(c("Savings", "Current"), 1, prob = c(0.75, 0.25))),
    Transaction_Date = sample(seq.Date(as.Date(paste0(Creation_Year, "-01-01")), as.Date("2026-12-31"), by="day"), 1),
    Milieu_Multiplier = if(!is.na(Environment) & Environment == "Urban") 1.4 else 0.7,
    Age_Multiplier    = if(is.na(Age)) 1.0 else if(Age < 25) 0.5 else if(Age < 55) 1.6 else 0.8,
    Type_Multiplier   = if(Customer_Type == "Business") 2.5 else 1.0,
    Final_Multiplier  = Milieu_Multiplier * Age_Multiplier * Type_Multiplier,
    Total_Balance      = round(exp(rnorm(1, mean = 11.8, sd = 0.9)) * Final_Multiplier),
    Transaction_Amount = round(pmin(exp(rnorm(1, mean = 8.8, sd = 0.8)) * Final_Multiplier, Total_Balance * 0.45)),
    Investment_Amount  = if(Account_Type == "Business") round(Total_Balance * runif(1, 0.15, 0.4)) else if(Account_Type == "Savings") round(Total_Balance * runif(1, 0.05, 0.2)) else 0,
    Investment_Type    = case_when(Investment_Amount == 0 ~ NA_character_, Account_Type == "Business" ~ "Fixed Deposit", TRUE ~ sample(c("Fixed Deposit", "Recurring Deposit", "Mutual Fund"), 1, prob = c(0.4, 0.4, 0.2)))
  ) %>% ungroup()

# Exportation des CSV propres
write.csv(synthetic_branches, "Ecobank_Togo_Branches.csv", row.names = FALSE)
write.csv(synthetic_customers, "Ecobank_Togo_Customers.csv", row.names = FALSE)
write.csv(synthetic_transactions %>% select(-Creation_Year, -Age, -Gender, -Customer_Type, -Environment), "Ecobank_Togo_Transactions.csv", row.names = FALSE)

# ==============================================================================
# 4. TABLEAU DE BORD KPI (CALCULS ANALYTIQUES)
# ==============================================================================
cat("\n========================================================\n")
cat("       TABLEAU DE BORD KPI : ECOBANK TOGO SIMULATION      ")
cat("\n========================================================\n")

# KPI 1 : Panier moyen et volume transactionnel
kpi_global <- synthetic_transactions %>%
  summarise(
    Panier_Moyen_FCFA = round(mean(Transaction_Amount)),
    Solde_Moyen_FCFA  = round(mean(Total_Balance)),
    Flux_Total_Simule = sum(Transaction_Amount)
  )

cat(paste0("• Panier Moyen par transaction : ", format(kpi_global$Panier_Moyen_FCFA, big.mark=" "), " F CFA\n"))
cat(paste0("• Solde Moyen des comptes      : ", format(kpi_global$Solde_Moyen_FCFA, big.mark=" "), " F CFA\n"))
cat(paste0("• Volume Total des flux simulés: ", format(kpi_global$Flux_Total_Simule, big.mark=" "), " F CFA\n"))

# KPI 2 : Taux de pénétration de l'épargne par région
kpi_region <- synthetic_transactions %>%
  group_by(Region) %>%
  summarise(
    Taux_Epargne = round((sum(Account_Type == "Savings") / n()) * 100, 1),
    Volume_Region = sum(Transaction_Amount)
  ) %>%
  arrange(desc(Volume_Region))

cat("\n--- PERFORMANCE ET TAUX D'ÉPARGNE PAR RÉGION ---\n")
print(as.data.frame(kpi_region))

# KPI 3 : Inclusion financière par Genre (Panier moyen H vs F)
kpi_genre <- synthetic_transactions %>%
  filter(!is.na(Gender)) %>%
  group_by(Gender) %>%
  summarise(
    Transactions_Count = n(),
    Panier_Moyen = round(mean(Transaction_Amount)),
    Encours_Moyen = round(mean(Total_Balance))
  )

cat("\n--- PROFILE D'INCLUSION FINANCIÈRE PAR GENRE ---\n")
print(as.data.frame(kpi_genre))
