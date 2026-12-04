# Replication Materials

This repository contains the replication materials associated with the following paper:

Title: Louvain-Analysis-of-Cryptocurrencies-Reaction-to-Market-Wide-Events

Authors: S.Levantesi, G. Piscopo, G. Rotundo

Journal: Applied Stochastic Models in Business and Industry

## Overview

The study investigates systemic risk and the evolution of network structures in cryptocurrency markets using Value-at-Risk (VaR), Conditional Value-at-Risk (CoVaR), and network analysis techniques.

## Data and replication code

The financial data used in this study were retrieved from Yahoo Finance: https://finance.yahoo.com/

The original dataset is provided in gzip-compressed CSV format (`crypto_data_2016-2026.csv.gz`) to comply with GitHub's file upload size limit. Compression is lossless and preserves all original observations.

The R script (`Main_GitHub.R`) reads the compressed dataset directly, without requiring manual decompression.

To reproduce the analysis, download both files, place them in the same working directory, and run the R script.

## Citation

If you use these materials in your research, please cite the original paper.
