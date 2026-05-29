# ECB External Statistics Data Challenge 2026

**Is global currency fragmentation reshaping exchange rate volatility and FX correlations?**  
Authors: Axel De Boni & Luca Ciobotaru

ECB/BIS External Statistics Conference 2026 — submission using ECB Data Portal (EXR).

## Overview
Analysis of FX dynamics (USD, JPY, GBP, CNY, CHF, AUD vs EUR) across  
normal and stress regimes (VIX-based), 2010–2025.

## Methods
- Rolling volatility (12-month & 3-month windows)
- Cross-currency dispersion as fragmentation indicator
- Pairwise correlation matrices (Low-VIX vs High-VIX)
- FX correlation networks (Fruchterman–Reingold layout)

## Key Finding
Global stress episodes are associated with **rising volatility dispersion**  
and a **reconfiguration of cross-currency co-movements**, consistent with  
FX market fragmentation rather than uniform synchronisation.

## Files
| File | Content |
|------|---------|
| `ECB.R` | Full R analysis script |
| `Rapport_BCE_VF_avant_relecture_axel_.pdf` | Data analysis report |
| `ESC3_Data_Challenge.pdf` | Competition brief |

## Dependencies (R)
```r
install.packages(c("tidyverse", "ggplot2", "corrplot", "igraph", "quantmod"))
```
