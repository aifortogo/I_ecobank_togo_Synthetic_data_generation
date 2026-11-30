# ==============================================================================
# SCRIPT DE PRODUCTION BANCAIRE : ECOBANK TOGO
# Intégration des Micro-Crédits, Simulation de Fraudes et Rapports de Performance
# ==============================================================================

if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)
library(lubridate)
library(scales)

set.seed(228) # Graine Togo

# Configuration des volumes de données
n_branches     <- 50
n_customers    <- 5000
n_transactions <- 15000

# ==============================================================================
# 1. SIMULATION DES STRUCTURES GÉOGRAPHIQUES ET DÉMOGRAPHIQUES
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

# DATASET 1: Agences Ecobank Togo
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

# DATASET 2: Clients avec Numéros de Compte Officiels (RIB UEMOA/Togo)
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
    
    # Génération du format officiel de compte (RIB Togo : TG + 22 caractères)
    Ecobank_RIB_Account = paste0("TG054", sprintf("%05d", Branch_ID), sprintf("%011d", Customer_ID), sprintf("%02d", (Customer_ID %% 97)))
  )

# ==============================================================================
# DATASET 3: MODULE DE MICRO-CRÉDITS (Financements et Projets de Développement)
# ==============================================================================
print("Simulation du portefeuille de micro-crédits...")

synthetic_credits <- synthetic_customers %>%
  filter(!is.na(Age)) %>%
  # Probabilité d'accès au crédit ajustée (forte chez les femmes entrepreneures et PME)
  mutate(Credit_Prob = case_when(
    Customer_Type == "Business" ~ 0.45,
    Gender == "F" & Environment == "Urban" ~ 0.35, # Profil commerçantes de Lomé
    Environment == "Rural" & Age > 25 ~ 0.20,      # Profil petits exploitants agricoles
    TRUE ~ 0.08
  )) %>%
  rowwise() %>%
  filter(runif(1) < Credit_Prob) %>%
  mutate(
    Credit_ID = 400000 + row_number(),
    Sector    = case_when(
      Customer_Type == "Business" ~ sample(c("Commerce", "Services", "Logistique"), 1),
      Environment == "Rural" ~ "Agriculture/Élevage",
      TRUE ~ sample(c("Artisanat", "Petit Commerce", "Consommation"), 1)
    ),
    # Montants en FCFA cohérents avec le tissu microéconomique local
    Credit_Amount = case_when(
      Sector == "Commerce" ~ round(runif(1, 5000000, 15000000)),
      Sector == "Agriculture/Élevage" ~ round(runif(1, 300000, 2000000)),
      TRUE ~ round(runif(1, 500000, 3500000))
    ),
    Interest_Rate = if_else(Sector == "Agriculture/Élevage", runif(1, 6.5, 9.5), runif(1, 10.0, 14.5)) %>% round(2),
    Credit_Status = sample(c("Actif", "Remboursé", "Défaut"), 1, prob = c(0.82, 0.13, 0.05))
  ) %>%
  ungroup() %>%
  select(Credit_ID, Customer_ID, Ecobank_RIB_Account, Sector, Credit_Amount, Interest_Rate, Credit_Status)

# ==============================================================================
# DATASET 4: TRANSACTIONS & MODULE DE SIMULATION DE FRAUDES BANCAIRES
# ==============================================================================
print("Simulation des transactions et injection de patterns de fraude...")

synthetic_transactions <- tibble(
  Transaction_ID     = 300000:(300000 + n_transactions - 1),
  Customer_ID        = sample(synthetic_customers$Customer_ID, size = n_transactions, replace = TRUE)
) %>%
  left_join(synthetic_customers %>% select(Customer_ID, Creation_Year, Age, Gender, Customer_Type, Environment, Ecobank_RIB_Account), by = "Customer_ID") %>%
  rowwise() %>%
  mutate(
    Account_Type = case_when(Customer_Type == "Business" ~ "Business", !is.na(Age) & Age < 25 ~ "Savings", TRUE ~ sample(c("Savings", "Current"), 1, prob = c(0.75, 0.25))),
    
    # Génération d'une heure de transaction réaliste
    Transaction_Hour = sample(0:23, 1, prob = c(rep(0.01, 6), rep(0.08, 12), rep(0.03, 6))), 
    Transaction_Date = sample(seq.Date(as.Date(paste0(Creation_Year, "-01-01")), as.Date("2026-12-31"), by="day"), 1),
    
    Milieu_Multiplier = if(!is.na(Environment) & Environment == "Urban") 1.4 else 0.7,
    Age_Multiplier    = if(is.na(Age)) 1.0 else if(Age < 25) 0.5 else if(Age < 55) 1.6 else 0.8,
    Type_Multiplier   = if(Customer_Type == "Business") 2.5 else 1.0,
    Final_Multiplier  = Milieu_Multiplier * Age_Multiplier * Type_Multiplier,
    
    Total_Balance      = round(exp(rnorm(1, mean = 11.8, sd = 0.9)) * Final_Multiplier),
    Transaction_Amount = round(pmin(exp(rnorm(1, mean = 8.8, sd = 0.8)) * Final_Multiplier, Total_Balance * 0.45)),
    
    Investment_Amount  = if(Account_Type == "Business") round(Total_Balance * runif(1, 0.15, 0.4)) else if(Account_Type == "Savings") round(Total_Balance * runif(1, 0.05, 0.2)) else 0,
    Investment_Type    = case_when(Investment_Amount == 0 ~ NA_character_, Account_Type == "Business" ~ "Fixed Deposit", TRUE ~ sample(c("Fixed Deposit", "Recurring Deposit", "Mutual Fund"), 1, prob = c(0.4, 0.4, 0.2))),
    
    # Étiquetage par défaut de la transaction
    Is_Fraud = 0
  ) %>% 
  ungroup()

# INJECTION DE VALEURS ABERRANTES : Simulation de 1.5% de transactions frauduleuses
print("Injection des patterns de fraude...")
n_frauds <- round(n_transactions * 0.015)
fraud_indices <- sample(1:n_transactions, n_frauds)

synthetic_transactions[fraud_indices, ] <- synthetic_transactions[fraud_indices, ] %>%
  mutate(
    Is_Fraud = 1,
    # Pattern de fraude 1 : Transactions de nuit (entre 1h et 4h du matin)
    Transaction_Hour = sample(1:4, n(), replace = TRUE),
    # Pattern de fraude 2 : Montant anormalement élevé vidant le compte (90% à 99% du solde)
    Transaction_Amount = round(Total_Balance * runif(n(), 0.90, 0.99))
  )

# Concatenation finale de la date et de l'heure
synthetic_transactions <- synthetic_transactions %>%
  mutate(Transaction_Timestamp = as.POSIXct(paste(Transaction_Date, sprintf("%02d:00:00", Transaction_Hour)), format="%Y-%m-%d %H:%M:%S"))

# ==============================================================================
# EXPORTATION DES BASES DE DONNÉES EN CSV
# ==============================================================================
print("Sauvegarde des fichiers de production...")
write.csv(synthetic_branches, "Ecobank_Togo_Branches.csv", row.names = FALSE)

write.csv(synthetic_customers %>% select(-Creation_Year, -Environment, -Region, -City), 
          "Ecobank_Togo_Customers.csv", row.names = FALSE)

write.csv(synthetic_transactions %>% select(Transaction_ID, Customer_ID, Ecobank_RIB_Account, Account_Type, Total_Balance, Transaction_Amount, Investment_Amount, Investment_Type, Transaction_Timestamp, Is_Fraud), 
          "Ecobank_Togo_Transactions.csv", row.names = FALSE)

write.csv(synthetic_credits, "Ecobank_Togo_Microcredits.csv", row.names = FALSE)

# ==============================================================================
# ANALYSE ET RAPPORT TECHNIQUE KPI
# ==============================================================================
cat("\n=======================================================================\n")
cat("          RAPPORT GLOBAL D'ACTIVITÉ : ECOBANK TOGO (SYNTHÉTIQUE)        ")
cat("\n=======================================================================\n")

# KPI Portefeuille Crédits
credit_summary <- synthetic_credits %>%
  summarise(Volume_Total = sum(Credit_Amount), Credit_Moyen = mean(Credit_Amount), Taux_Defaut = (sum(Credit_Status == "Défaut") / n()) * 100)

cat(paste0("• Volume total du portefeuille de micro-crédits : ", format(credit_summary$Volume_Total, big.mark = " "), " F CFA\n"))


cat(paste0("• Montant moyen accordé par micro-crédit       : ", format(round(credit_summary$Credit_Moyen), big.mark = " "), " F CFA\n"))


cat(paste0("• Taux de défaut constaté sur le portefeuille   : ", round(credit_summary$Taux_Defaut, 2), " %\n"))


###########################KPI Fraude Bancaire


fraud_summary <- synthetic_transactions %>%group_by(Is_Fraud) %>%summarise(Panier_Moyen = mean(Transaction_Amount), Count = n())
cat("\n--- ANALYSE COMPARATIVE DES COMPORTEMENTS (FRAUDE VS NORMAL) ---\n")
print(as.data.frame(fraud_summary))
cat("\nSimulation terminée avec succès. 4 fichiers CSV générés dans votre environnement.\n")
