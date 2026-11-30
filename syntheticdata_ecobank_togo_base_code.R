# ==============================================================================
# SCRIPT DE GÉNÉRATION DE DONNÉES SYNTHÉTIQUES POUR ECOBANK TOGO
# Basé sur la structure des jeux de données fournis
# ==============================================================================

# Charger les packages nécessaires
# if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")


# 1. Chargement des packages requis
library(tidyverse)
library(lubridate)

# Fixer la graine aléatoire pour la reproductibilité
set.seed(228) # Code pays du Togo 🇹🇬

# Nombre de lignes à générer (Ajustable selon vos besoins)
n_branches     <- 150
n_customers    <- 2000
n_transactions <- 5000

# ==============================================================================
# SÉLECTION DES SPÉCIFICATIONS TOGO (ECOBANK)
# ==============================================================================

togo_regions <- c("Maritime", "Plateaux", "Centrale", "Kara", "Savanes")
togo_region_probs <- c(0.45, 0.20, 0.12, 0.13, 0.10) # Concentration forte sur le Maritime/Lomé

togo_cities_mapping <- list(
  "Maritime" = c("Lomé", "Aného", "Tsévié"),
  "Plateaux" = c("Atakpamé", "Kpalimé"),
  "Centrale" = c("Sokodé", "Blitta"),
  "Kara"     = c("Kara", "Bafilo"),
  "Savanes"  = c("Dapaong", "Mango")
)

customer_types <- c("Individual", "Business", "Employee")
account_types  <- c("Savings", "Current", "Business")
investment_types <- c("Fixed Deposit", "Recurring Deposit", "Mutual Fund")

# ==============================================================================
# DATASET 1: BRANCHES (Agences ECOBANK Togo)
# ==============================================================================

print("Génération du dataset Branches...")

synthetic_branches <- tibble(
  Branch_ID = 1000:(1000 + n_branches - 1),
  Region    = sample(togo_regions, size = n_branches, replace = TRUE, prob = togo_region_probs)
) %>%
  rowwise() %>%
  mutate(
    # Sélection probabiliste d'une ville cohérente avec la région
    City = sample(togo_cities_mapping[[Region]], 1),
    
    # Échelle financière adaptée en FCFA (XOF)
    Firm_Revenue = round(rnorm(1, mean = 45000000, sd = 15000000)), 
    Expenses     = round(Firm_Revenue * runif(1, 0.6, 0.95))
  ) %>%
  ungroup() %>%
  mutate(
    # Recalcul strict de la marge de profit basée sur les variables synthétisées
    Profit_Margin = round(((Firm_Revenue - Expenses) / Firm_Revenue) * 100, 2)
  )

# Introduire artificiellement quelques valeurs manquantes (NA) pour coller au dataset source
synthetic_branches$Firm_Revenue[sample(1:n_branches, 5)] <- NA

# ==============================================================================
# DATASET 2: CUSTOMERS (Clients ECOBANK Togo)
# ==============================================================================

print("Génération du dataset Clients...")

synthetic_customers <- tibble(
  Customer_ID   = 200000:(200000 + n_customers - 1),
  Age           = round(rnorm(n_customers, mean = 38, sd = 12) %>% pmax(18) %>% pmin(85)),
  Customer_Type = sample(customer_types, size = n_customers, replace = TRUE, prob = c(0.4, 0.35, 0.25)),
  Bank_Name     = "ECOBANK",
  Branch_ID     = sample(synthetic_branches$Branch_ID, size = n_customers, replace = TRUE)
) %>%
  # Joindre les infos géographiques réelles des agences pour éviter les incohérences agence/ville
  left_join(synthetic_branches %>% select(Branch_ID, City, Region), by = "Branch_ID")

# Injection de valeurs manquantes (NA) conformes au profil de qualité du fichier source [2]
synthetic_customers$Age[sample.int(n_customers, 30)]           <- NA
synthetic_customers$Customer_Type[sample.int(n_customers, 25)] <- NA
synthetic_customers$City[sample.int(n_customers, 15)]          <- NA

# ==============================================================================
# DATASET 3: TRANSACTIONS (Transactions financières en FCFA)
# ==============================================================================

print("Génération du dataset Transactions...")

# Génération de dates de transactions aléatoires sur les 3 dernières années
start_date <- as.Date("2024-01-01")
end_date   <- as.Date("2026-12-31")
date_pool  <- seq.Date(start_date, end_date, by="day")

synthetic_transactions <- tibble(
  Transaction_ID     = 300000:(300000 + n_transactions - 1),
  Customer_ID        = sample(synthetic_customers$Customer_ID, size = n_transactions, replace = TRUE),
  Account_Type       = sample(account_types, size = n_transactions, replace = TRUE),
  
  # Conversion financière cohérente avec l'économie togolaise (Montants en FCFA)
  Total_Balance      = round(exp(rnorm(n_transactions, mean = 12, sd = 1.2))), 
  Transaction_Amount = round(exp(rnorm(n_transactions, mean = 9, sd = 1.1))),
  Investment_Amount  = round(exp(rnorm(n_transactions, mean = 11, sd = 1.3))),
  
  Investment_Type    = sample(investment_types, size = n_transactions, replace = TRUE),
  Transaction_Date   = sample(date_pool, size = n_transactions, replace = TRUE)
) %>%
  mutate(
    # S'assurer que le montant de la transaction ne dépasse pas absurdement le solde
    Transaction_Amount = pmin(Transaction_Amount, Total_Balance * 0.5)
  )

# ==============================================================================
# VÉRIFICATION ET EXPORTATION
# ==============================================================================

print("--- APERÇU DES AGENCES SYNTHÉTIQUES (TOGO) ---")
print(head(synthetic_branches))

print("--- APERÇU DES CLIENTS SYNTHÉTIQUES (ECOBANK) ---")
print(head(synthetic_customers))

print("--- APERÇU DES TRANSACTIONS (FCFA) ---")
print(head(synthetic_transactions))

# Décommentez les lignes ci-dessous pour exporter les fichiers en CSV sur votre machine :
# write.csv(synthetic_branches, "Ecobank_Togo_Branches.csv", row.names = FALSE)
# write.csv(synthetic_customers, "Ecobank_Togo_Customers.csv", row.names = FALSE)
# write.csv(synthetic_transactions, "Ecobank_Togo_Transactions.csv", row.names = FALSE)
