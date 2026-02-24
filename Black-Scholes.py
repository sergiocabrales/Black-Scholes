# INGENIERÍA FINANCIERA
##################################################
# Se cargan las librerias o paquetes que se necesitan

# pip install yfinance pandas numpy scipy mplfinance
import numpy as np
import pandas as pd
import yfinance as yf
import mplfinance as mpf
from scipy.stats import norm

##########################################################################
# Apple
# Download Current Stock Quote

aapl = yf.Ticker("AAPL")
print(aapl.info.get("currentPrice"))

# Load and Manage Data from Multiple Sources

AAPL = yf.download("AAPL")

# AAPL = yf.download("SPY", start="2000-01-01", end="2016-06-30", auto_adjust=True)

print(AAPL)

# daily, weekly, monthly returns
daily_return   = AAPL["Close"].pct_change()                          # returns by day
weekly_return  = AAPL["Close"].resample("W").last().pct_change()     # returns by week
monthly_return = AAPL["Close"].resample("ME").last().pct_change()    # returns by month

print(daily_return)
print(weekly_return)
print(monthly_return)

log_return = np.log(AAPL["Close"] / AAPL["Close"].shift(1))
print(log_return)

# Charting
mpf.plot(AAPL.tail(180), type="ohlc")
mpf.plot(AAPL.tail(180), type="candle", style="yahoo",
         mav=(12, 26), volume=True,
         title="AAPL")

# Return and Volatility I
dAAPL = np.log(AAPL["Close"]).diff()
vol   = dAAPL.std() * np.sqrt(252)

# Return and Volatility II
ret = np.log(AAPL["Close"]) - np.log(AAPL["Close"].shift(1))
vol = ret.std(skipna=True) * np.sqrt(252)


# Black-Scholes Option Value
def blackscholes(S, X, r, T, sigma):
    price = [0, 0]
    d1 = (np.log(S / X) + (r + sigma**2 / 2) * T) / (sigma * np.sqrt(T))
    d2 = d1 - sigma * np.sqrt(T)
    price[0] = S * norm.cdf(d1) - X * np.exp(-r * T) * norm.cdf(d2)   # Call price
    price[1] = X * np.exp(-r * T) * norm.cdf(-d2) - S * norm.cdf(-d1) # Put price
    return price


# Black-Scholes
print(blackscholes(150, 160, 0.05, 1, float(vol)))
