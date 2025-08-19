import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
from datetime import datetime, timedelta

np.random.seed(42)

start_date = datetime(2020, 1, 1)
end_date = datetime(2024, 12, 31)
date_range = pd.date_range(start=start_date, end=end_date, freq='D')

n_days = len(date_range)
trend = np.linspace(100, 150, n_days)
seasonal = 10 * np.sin(2 * np.pi * np.arange(n_days) / 365.25)
noise = np.random.normal(0, 5, n_days)
values = trend + seasonal + noise

df = pd.DataFrame({
    'date': date_range,
    'value': values
})
df.set_index('date', inplace=True)

print("Time Series Data Overview:")
print(f"Data shape: {df.shape}")
print(f"Date range: {df.index.min()} to {df.index.max()}")
print(f"Basic statistics:\n{df.describe()}")

monthly_avg = df.resample('ME').mean()
yearly_avg = df.resample('YE').mean()

print(f"\nMonthly averages (first 5):")
print(monthly_avg.head())

print(f"\nYearly averages:")
print(yearly_avg)

df['rolling_30'] = df['value'].rolling(window=30).mean()
df['rolling_365'] = df['value'].rolling(window=365).mean()

fig, axes = plt.subplots(3, 1, figsize=(12, 10))

axes[0].plot(df.index, df['value'], alpha=0.7, label='Original Data')
axes[0].plot(df.index, df['rolling_30'], color='red', label='30-day Moving Average')
axes[0].set_title('Time Series with 30-day Moving Average')
axes[0].legend()
axes[0].grid(True, alpha=0.3)

monthly_avg.plot(ax=axes[1], marker='o', color='green')
axes[1].set_title('Monthly Averages')
axes[1].grid(True, alpha=0.3)

yearly_avg.plot(ax=axes[2], marker='s', color='blue', linewidth=2)
axes[2].set_title('Yearly Averages')
axes[2].grid(True, alpha=0.3)

plt.tight_layout()
plt.savefig('time_series_analysis.png', dpi=300, bbox_inches='tight')
plt.close()

seasonal_decomp = df['value'].groupby([df.index.month, df.index.day]).mean()
print(f"\nSeasonal pattern (average by month-day):")
print(seasonal_decomp.head(10))

correlation_matrix = df[['value', 'rolling_30', 'rolling_365']].corr()
print(f"\nCorrelation matrix:")
print(correlation_matrix)

plt.figure(figsize=(8, 6))
sns.heatmap(correlation_matrix, annot=True, cmap='coolwarm', center=0)
plt.title('Correlation Matrix')
plt.tight_layout()
plt.savefig('correlation_matrix.png', dpi=300, bbox_inches='tight')
plt.close()

print("\nTime series analysis completed successfully!")
print("Generated files: time_series_analysis.png, correlation_matrix.png")