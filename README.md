# Time-series-analysis-project 
Project carried out during the course of economic statistics of the University of Florence.

Analysis of an economic time series, via ARIMA, to forecast the trend of renewable energy production in the U.S. which should increase by 10% after one year. (TSA-Total.Renewable.Energy.Production.R)

Analyzed financial time series data, via GARCH, on Generali S.P.A.'s stock exchange performance, applying advanced statistical models to predict market trends and provide actionable insights for investors, resulting in improved investment decision-making. (TSA FINANZIARIA.R)

The other scripts contain useful functions that can be invoked in the main scripts. 
Both main scripts can be used again for any type of time series analysis adapting them to the need

The full report is in `Relazione di statistica economica.pdf`.

## Data
The data files are not included. To run the scripts, put them in the repository folder and open R there:
- `_Renewable_Energy_Production_and_Consumption_by_Source.xlsx`: monthly U.S. renewable energy production by source (U.S. Energy Information Administration)
- `G.MI-2.csv`: daily stock prices of Generali S.p.A. from Yahoo Finance (ticker `G.MI`)

## License
The two main scripts were developed from templates provided during the course, and the function files (`TSA-Useful-Functions.R`, `TSA-Predict-Student-Functions.R`, `TSA-Finance-Functions.R`, `CalendarEffects-Student-Functions.R`) were provided by the course instructor. The MIT License (see `LICENSE`) covers only my own code; the course materials are not covered by it.
