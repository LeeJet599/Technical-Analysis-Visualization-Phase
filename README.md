# Technical-Analysis-Visualization-Phase

Technical-Analysis-Visualization-Phase
Design and implement a portfolio visualization dashboard using R Shiny

Portfolio Visualization Dashboard
Project Description
This project is an interactive R Shiny dashboard that fetches historical stock data (defaulting to AAPL) from Yahoo Finance. It allows the user to:

Filter by a custom date range.
Visualize the stock price as a Line, Candlestick, or Area chart.
Overlay technical indicators including 20 & 50-day Simple Moving Averages (SMA), Relative Strength Index (RSI), and Moving Average Convergence Divergence (MACD).
Automatically generate and annotate Buy (green) and Sell (red) signals based on the crossover of the 20-day and 50-day moving averages.
How to Run
Clone this repository or download the app.R file.
Open app.R in RStudio.
Ensure you have the required packages installed by running: install.packages(c("shiny", "ggplot2", "quantmod", "patchwork")).
Click the "Run App" button in RStudio.
