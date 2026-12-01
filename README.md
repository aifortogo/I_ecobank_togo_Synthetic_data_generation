# Who is this for? :
**Sharing data science, analytics and AI knowledge to inspire the next generation of practitioners in Togo and West Africa.**

Good AI starts with a real problem, not a tool. This initiative turns AI ideas into **practical business cases** that help people and organisations in the region, step by step: from the business question, to the data, to the model, to the decision.

Real data is often out of reach because of privacy, banking secrecy and confidentiality. So everything shared here uses **synthetic data**. You can learn, reuse and adapt it freely, with no confidentiality risk.

**The goal is to encourage emulation**: to show what is possible, to give you a starting point, and to invite you to build on it, improve it, share your own cases, and from there build your own needed AI tools.

# Synthetic banking data for Ecobank Togo 🇹🇬

**Step 1 of the [AI for Togo](https://github.com/aifortogo) use case "Customer churn in retail banking".**

Real banking data is rarely available for learning or prototyping: privacy rules, banking secrecy and confidentiality agreements get in the way. This project shows that you can still get started. It builds a realistic **synthetic** banking dataset for Togo from simple business hypotheses, using R, and uses it for first analyses.

> **Disclaimer.** All data in this repository is **fictional and randomly generated**. It contains no real customer information. The project uses Ecobank Togo as a study case only and is **not affiliated with, endorsed by or based on data from Ecobank**.

## What you get

Generated with a fixed seed (`set.seed(228)`), so results are reproducible.

| File (in `Data_Out/`) | Content |
|---|---|
| `Ecobank_Togo_Branches.csv` | 50 branches, by region and urban / rural setting |
| `Ecobank_Togo_Customers.csv` | 5,000 customers (age, gender, customer type, branch, RIB-style account number) |
| `Ecobank_Togo_Transactions.csv` | 15,000 transactions (account type, balance, amount, investment type, timestamp, fraud flag) |
| `Ecobank_Togo_Microcredits.csv` | Micro-credit portfolio linked to customers (amount, status, default) |
| `ecobank_togo_customer_targets.csv` | One row per customer with three rule-based targets: churn, retention, cross-sell campaign |
| `ecobank_plot_*.png` | Three charts: churn by region, balances of retention targets, campaign eligibility |

Realism features added on purpose: urban / rural and regional distributions, customer growth over time, missing values, fraud patterns (for example suspicious night-time transactions and amount outliers), and credit eligibility depending on gender, setting and age.

## KPIs explored in the report

- **Fraud**: comparison of fraudulent and normal transactions, and fraud rate by channel
- **Channel usage**: market share and average basket size by channel
- **Credit risk**: overall default rate on micro-loans (about 4 % in the generated portfolio)
- **Customer targets**: about 13 % of customers flagged as churn risk and about 10 % as retention priority

These figures describe the synthetic data only. They say nothing about real customers.

## Important to know

The three targets (`Target_Churn`, `Target_Retention`, `Target_Campaign`) are defined by **business rules** (balance, last activity, credit default, and so on), not observed behaviour. They are a starting point for demonstrations. Training a model on rules you wrote yourself will mostly rediscover those rules, so treat the next steps as a learning exercise.

## The full report

Open `ecobank_togo_Synthetic_data_generation.html` in a browser. It walks through the context, the method, the code and the results step by step.

## How to run

```r
install.packages(c("tidyverse", "lubridate", "scales", "data.table", "kableExtra"))
# Run the script from the project folder; outputs are written to Data_Out/
```

## Next steps

- [ ] Exploratory analysis of the targets
- [ ] Churn model and evaluation
- [ ] Interactive dashboard (flexdashboard / Shiny)
- [ ] From model to business case: costs, benefits and actions

## Contribute

Ideas, improvements, corrections and translations are welcome.
Open an **Issue**, or fork the repository and send a **Pull Request**. Please use synthetic or public data only.

## License

MIT, see `LICENSE`. You are free to use, adapt and share, with attribution.

## Author

Maurice Teko, [AI for Togo](https://github.com/aifortogo)
