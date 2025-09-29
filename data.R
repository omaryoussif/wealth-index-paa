# Data file that has raw values for USD/EGP conversions, governorate mappings, GDP, etc..


# Load additional data such as exchange rates, mappings, etc.

# Exchange rate source: World Bank: https://data.worldbank.org/indicator/PA.NUS.FCRF?end=2019&start=1999&view=chart
usd_egp <- data.frame(
  year = 1999:2019,
  rate = c(3.42, 3.47, 3.95, 4.51, 5.54, 6.20, 5.78, 5.73, 5.65, 5.44, 
           5.55, 5.63, 5.94, 6.07, 6.87, 7.14, 7.72, 8.88, 18.07, 17.88, 16.83))

usd_ils <- data.frame(
  year = 1996:2019,
  rate = c(
    3.19, 3.45, 3.80, 4.14, 4.08, 4.21, 4.74, 4.55, 4.48, 4.49, 4.46, 4.11, 3.59, 3.93, 3.74, 3.58, 3.86, 3.61, 3.58, 3.89, 3.84, 3.60, 3.59, 3.56)
)

# Jordanian dinars are pegged to USD
usd_jod <- data.frame(
  year = 1999:2019,
  rate = c(0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71, 0.71)
)

# Conversion rates from all USDs from 1999-2020 to 2020 USD (source world bank)
usd_cpi_data <- data.frame(
  year = 1996:2020,
  cpi = c(156.9, 160.5, 163.0, 166.6, 172.2, 177.1, 179.9, 184.0, 188.9, 195.3, 201.6, 207.3, 215.3, 214.5, 218.1, 224.9, 229.6, 233.0, 236.7, 240.0, 245.1, 251.1, 255.7, 258.8, 260.5)
)
usd_cpi_data$conversion_factor_2020 <- 260.5 / usd_cpi_data$cpi

# Mapping all Egyptian governorates (as listed in HIECS) to be standardized to 
# the 2008 DHS classifications due to the change in governorates over time
egypt_region_mappings <- list(
  "1999" = c(
    "Cairo" = "Cairo", "Alexandria" = "Alexandria", "Port Said" = "Port Said", "Suez" = "Suez", 
    "Damietta" = "Damietta", "Dakahlia" = "Dakahlia", "Sharkia" = "Sharkia", "Qualioubia" = "Kalyubia", 
    "Kafr Elsheikh" = "Kafr El-Sheikh", "Gharbia" = "Gharbia", "Monofia" = "Menoufia", "Beheira" = "Behera", 
    "Ismailya" = "Ismailia", "Giza" = "Giza", "Bani Swef" = "Beni Suef", "Fayoum" = "Fayoum", "Menia" = "Menya", 
    "Assiut" = "Assiut", "Sohag" = "Souhag", "Qena" = "Qena", "Aswan" = "Aswan", "Luxor" = "Qena", 
    "Elbahr Elahmar" = "Frontier Governorates", "Elwadi Elgadid" = "Frontier Governorates", 
    "Matrouh" = "Frontier Governorates", "North Sinai" = "Frontier Governorates", "South Sinai" = "Frontier Governorates"
  ),
  "2004" = c(
    "Cairo" = "Cairo", "Alexandria" = "Alexandria", "Port Said" = "Port Said", "Suez" = "Suez", 
    "Damietta" = "Damietta", "Dakahlia" = "Dakahlia", "Sharkia" = "Sharkia", "Qualioubia" = "Kalyubia", 
    "Kafr Elsheikh" = "Kafr El-Sheikh", "Gharbia" = "Gharbia", "Monofia" = "Menoufia", "Beheira" = "Behera", 
    "Ismailya" = "Ismailia", "Giza" = "Giza", "Bani Swef" = "Beni Suef", "Fayoum" = "Fayoum", "Menia" = "Menya", 
    "Assiut" = "Assiut", "Sohag" = "Souhag", "Qena" = "Qena", "Aswan" = "Aswan", "Luxor" = "Qena", 
    "Elbahr Elahmar" = "Frontier Governorates", "Elwadi Elgadid" = "Frontier Governorates", 
    "Matrouh" = "Frontier Governorates", "North Sinai" = "Frontier Governorates", "South Sinai" = "Frontier Governorates"
  ),
  "2008" = c(
    "Alexandria" = "Alexandria", "Assiut" = "Assiut", "Aswan" = "Aswan", "Beheira" = "Behera", "Bani Swef" = "Beni Suef", 
    "Cairo" = "Cairo", "Dakahlia" = "Dakahlia", "Damietta" = "Damietta", "Fayoum" = "Fayoum", 
    "Elbahr Elahmar" = "Frontier Governorates", "Elwadi Elgadid" = "Frontier Governorates", "Matrouh" = "Frontier Governorates", 
    "North Sinai" = "Frontier Governorates", "South Sinai" = "Frontier Governorates", "Gharbia" = "Gharbia", 
    "Giza" = "Giza", "Ismailya" = "Ismailia", "Kafr Elsheikh" = "Kafr El-Sheikh", "Qualioubia" = "Kalyubia", 
    "Monofia" = "Menoufia", "Menia" = "Menya", "Port Said" = "Port Said", "Qena" = "Qena", "Luxor" = "Qena", 
    "Sharkia" = "Sharkia", "Sohag" = "Souhag", "Suez" = "Suez", "Frontier Governorates" = "Frontier Governorates"
  ),
  "2010" = c(
    "Cairo" = "Cairo", "Alexandria" = "Alexandria", "Port Said" = "Port Said", "Suez" = "Suez", 
    "Helwan" = "Cairo", "6 of October" = "Giza", "Damietta" = "Damietta", "Dakahlia" = "Dakahlia", 
    "Sharkia" = "Sharkia", "Qualioubia" = "Kalyubia", "Kafr Elsheikh" = "Kafr El-Sheikh", "Gharbia" = "Gharbia", 
    "Monofia" = "Menoufia", "Beheira" = "Behera", "Ismailya" = "Ismailia", "Giza" = "Giza", "Bani Swef" = "Beni Suef", 
    "Fayoum" = "Fayoum", "Menia" = "Menya", "Assiut" = "Assiut", "Sohag" = "Souhag", "Qena" = "Qena", "Aswan" = "Aswan", 
    "Luxor" = "Qena", "Elbahr Elahmar" = "Frontier Governorates", "Elwadi Elgadid" = "Frontier Governorates", 
    "Matrouh" = "Frontier Governorates", "North Sinai" = "Frontier Governorates", "South Sinai" = "Frontier Governorates"
  ),
  "2012" = c(
    "Cairo" = "Cairo", "Alexandria" = "Alexandria", "Port Said" = "Port Said", "Suez" = "Suez", 
    "Helwan" = "Cairo", "6 of October" = "Giza", "Damietta" = "Damietta", "Dakahlia" = "Dakahlia", 
    "Sharkia" = "Sharkia", "Qualioubia" = "Kalyubia", "Kafr Elsheikh" = "Kafr El-Sheikh", "Gharbia" = "Gharbia", 
    "Monofia" = "Menoufia", "Beheira" = "Behera", "Ismailya" = "Ismailia", "Giza" = "Giza", "Bani Swef" = "Beni Suef", 
    "Fayoum" = "Fayoum", "Menia" = "Menya", "Assiut" = "Assiut", "Sohag" = "Souhag", "Qena" = "Qena", "Aswan" = "Aswan", 
    "Luxor" = "Qena", "Elbahr Elahmar" = "Frontier Governorates", "Elwadi Elgadid" = "Frontier Governorates", 
    "Matrouh" = "Frontier Governorates", "North Sinai" = "Frontier Governorates", "South Sinai" = "Frontier Governorates"
  ),
  "2015" = c(
    "Alexandria" = "Alexandria", "Aswan" = "Aswan", "Assiut" = "Assiut", "Bani Swef" = "Beni Suef", 
    "Beheira" = "Behera", "Cairo" = "Cairo", "Damietta" = "Damietta", "Dakahlia" = "Dakahlia", 
    "Elbahr Elahmar" = "Frontier Governorates", "Elwadi Elgadid" = "Frontier Governorates", "Fayoum" = "Fayoum", 
    "Gharbia" = "Gharbia", "Giza" = "Giza", "Ismailya" = "Ismailia", "Kafr Elsheikh" = "Kafr El-Sheikh", 
    "Luxor" = "Qena", "Matrouh" = "Frontier Governorates", "Menia" = "Menya", "Monofia" = "Menoufia", 
    "North Sinai" = "Frontier Governorates", "Port Said" = "Port Said", "Qualioubia" = "Kalyubia", 
    "Qena" = "Qena", "Sharkia" = "Sharkia", "Sohag" = "Souhag", "South Sinai" = "Frontier Governorates", 
    "Suez" = "Suez", "Frontier Governorates" = "Frontier Governorates"
  ),
  "2017" = c(
    "Alexandria" = "Alexandria", "Assiut" = "Assiut", "Aswan" = "Aswan", "Beheira" = "Behera", 
    "Bani Swef" = "Beni Suef", "Cairo" = "Cairo", "Dakahlia" = "Dakahlia", "Damietta" = "Damietta", 
    "Fayoum" = "Fayoum", "Elbahr Elahmar" = "Frontier Governorates", "Elwadi Elgadid" = "Frontier Governorates", 
    "Matrouh" = "Frontier Governorates", "North Sinai" = "Frontier Governorates", "South Sinai" = "Frontier Governorates", 
    "Gharbia" = "Gharbia", "Giza" = "Giza", "Ismailya" = "Ismailia", "Kafr Elsheikh" = "Kafr El-Sheikh", 
    "Qualioubia" = "Kalyubia", "Monofia" = "Menoufia", "Menia" = "Menya", "Port Said" = "Port Said", 
    "Qena" = "Qena", "Luxor" = "Qena", "Sharkia" = "Sharkia", "Sohag" = "Souhag", "Suez" = "Suez", 
    "Frontier Governorates" = "Frontier Governorates"
  )
)

jordan_region_mappings <- list(
  "2002" = c(
    "Amman" = "Amman", "Al-Balqa" = "Al-Balqa", "Az Zarqa" = "Az Zarqa", "Madaba" = "Madaba",
    "Irbid" = "Irbid", "Al-Mafraq" = "Al-Mafraq", "Jerash" = "Jerash", "Ajloun" = "Ajloun",
    "Al-Karak" = "Al-Karak", "Al-Tafilah" = "Al-Tafilah", "Maan" = "Maan", "Al-Aqaba" = "Al-Aqaba"
  ),
  "2006" = c(
    "Amman" = "Amman", "Al-Balqa" = "Al-Balqa", "Az Zarqa" = "Az Zarqa", "Madaba" = "Madaba",
    "Irbid" = "Irbid", "Al-Mafraq" = "Al-Mafraq", "Jerash" = "Jerash", "Ajloun" = "Ajloun",
    "Al-Karak" = "Al-Karak", "Al-Tafilah" = "Al-Tafilah", "Maan" = "Maan", "Al-Aqaba" = "Al-Aqaba"
  ),
  "2008" = c(
    "Amman" = "Amman", "Al-Balqa" = "Al-Balqa", "Az Zarqa" = "Az Zarqa", "Madaba" = "Madaba",
    "Irbid" = "Irbid", "Al-Mafraq" = "Al-Mafraq", "Jerash" = "Jerash", "Ajloun" = "Ajloun",
    "Al-Karak" = "Al-Karak", "Al-Tafilah" = "Al-Tafilah", "Maan" = "Maan", "Al-Aqaba" = "Al-Aqaba"
  ),
  "2010" = c(
    "Amman" = "Amman", "Al-Balqa" = "Al-Balqa", "Az Zarqa" = "Az Zarqa", "Madaba" = "Madaba",
    "Irbid" = "Irbid", "Al-Mafraq" = "Al-Mafraq", "Jerash" = "Jerash", "Ajloun" = "Ajloun",
    "Al-Karak" = "Al-Karak", "Al-Tafilah" = "Al-Tafilah", "Maan" = "Maan", "Al-Aqaba" = "Al-Aqaba"
  ),
  "2013" = c(
    "Amman" = "Amman", "Al-Balqa" = "Al-Balqa", "Az Zarqa" = "Az Zarqa", "Madaba" = "Madaba",
    "Irbid" = "Irbid", "Al-Mafraq" = "Al-Mafraq", "Jerash" = "Jerash", "Ajloun" = "Ajloun",
    "Al-Karak" = "Al-Karak", "Al-Tafilah" = "Al-Tafilah", "Maan" = "Maan", "Al-Aqaba" = "Al-Aqaba"
  )
)

palestine_region_mappings <- list(
  "1996" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "1997" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "1998" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "2004" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "2005" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "2006" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "2007" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "2009" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "2010" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "2011" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"),
  "2017" = c(
    "West Bank" = "West Bank", "Gaza Strip" = "Gaza Strip"))


# Egypt GDP per capita, sourced from the World Bank (converted from 2015 USD to 2020 USD)
conversion_factor_2015 <- usd_cpi_data$conversion_factor_2020[usd_cpi_data$year == 2015]
egypt_gdp <- data.frame(
  year = 1999:2019,
  rate = c(2416.4 * conversion_factor_2015, 2517.6 * conversion_factor_2015, 2553.5 * conversion_factor_2015, 2560.5 * conversion_factor_2015, 2587.6 * conversion_factor_2015, 2639.3 * conversion_factor_2015, 
           2703.2 * conversion_factor_2015, 2832.5 * conversion_factor_2015, 2974.7 * conversion_factor_2015, 3125.7 * conversion_factor_2015, 3208.5 * conversion_factor_2015, 3305.9 * conversion_factor_2015, 
           3290.8 * conversion_factor_2015, 3288.8 * conversion_factor_2015, 3283.7 * conversion_factor_2015, 3301.2 * conversion_factor_2015, 3370.4 * conversion_factor_2015, 3443.6 * conversion_factor_2015, 
           3517.6 * conversion_factor_2015, 3635.4 * conversion_factor_2015, 3769 * conversion_factor_2015)
)

jordan_gdp <- data.frame(
  year = 1999:2019,
  rate = c(3561.5 * conversion_factor_2015, 3635.3 * conversion_factor_2015, 3747.5 * conversion_factor_2015, 3879.9 * conversion_factor_2015, 3951 * conversion_factor_2015, 4183.9 * conversion_factor_2015, 
           4408.3 * conversion_factor_2015, 4453.7 * conversion_factor_2015, 4521.7 * conversion_factor_2015, 4731.6 * conversion_factor_2015, 4861.1 * conversion_factor_2015, 4865.5 * conversion_factor_2015,
           4873 * conversion_factor_2015, 4920.9 * conversion_factor_2015, 4732.4 * conversion_factor_2015, 4348.2 * conversion_factor_2015, 4064.3 * conversion_factor_2015, 3949.6 * conversion_factor_2015,
           3948 * conversion_factor_2015, 3929.7 * conversion_factor_2015, 3909.3 * conversion_factor_2015)
)

palestine_gdp <- data.frame(
  year = 1996:2019,
  rate = c(2118.8 * conversion_factor_2015, 2323.2 * conversion_factor_2015, 2598.2 * conversion_factor_2015, 2732.9 * conversion_factor_2015, 2436 * conversion_factor_2015, 2153.5 * conversion_factor_2015, 1837 * conversion_factor_2015, 2041.6 * conversion_factor_2015, 2426.4 * conversion_factor_2015, 
           2632.2 * conversion_factor_2015, 2540.3 * conversion_factor_2015, 2570 * conversion_factor_2015, 2686 * conversion_factor_2015, 2840 * conversion_factor_2015, 2927.1 * conversion_factor_2015,
           3128.1 * conversion_factor_2015, 3237.9 * conversion_factor_2015, 3309.6 * conversion_factor_2015, 3227.8 * conversion_factor_2015, 3272.2 * conversion_factor_2015, 3483.1 * conversion_factor_2015, 
           3463 * conversion_factor_2015, 3417.8 * conversion_factor_2015, 3378.4 * conversion_factor_2015)
)

# Getting consumption part of Egypt's GDP (data sourced from the World Bank)
# Note: The data source listed the consumption percentage, which we use to get the numbers
egypt_consume <- data.frame(
  year = 1999:2019,
  rate = c(86.6, 87.1, 86.6, 86.4, 85.7, 84.4, 84.3, 82.9, 83.7, 83.2, 87.4, 85.7, 87, 91.9, 92.1, 94.8, 94.2, 94.5, 95.7, 91.2, 87.8)
)
egypt_consume$rate <- (egypt_consume$rate / 100) * egypt_gdp$rate

jordan_consume <- data.frame(
  year = 1999:2019,
  rate = c(96.3, 104.3, 104, 99.1, 100.1, 102.9, 107.3, 105.7, 107.3, 92.8, 89.5, 85.2, 93.9, 96.4, 102.3, 99.9, 97.4, 96.5, 95.9, 93.9, 91.1)
)
jordan_consume$rate <- (jordan_consume$rate / 100) * jordan_gdp$rate

palestine_consume <- data.frame(
  year = 1996:2019,
  rate = c(121.2, 120.6, 118.1, 117.8, 115.1, 121.9, 123.3, 121.9, 127.2, 130, 130.8, 131.7, 126, 125, 119, 117.1, 114.4, 112.9, 114.4, 113.4, 111.4, 109.4, 110.9, 110.7)
)
palestine_consume$rate <- (palestine_consume$rate / 100) * palestine_gdp$rate

# Egypt's Gini Index, sourced from the World Bank
egypt_gini <- data.frame(
  year = 1999:2019,
  rate = c(32.8, 32.7, 32.6, 32.5, 32.4, 31.8, 31.6, 31.4, 31.2, 31.1, 30.8, 30.5, 30.2, 28.3, 29.5, 30.5, 31.8, 31.65, 31.5, 31.7, 31.9) * 0.01
)
  
# Jordan's Gini Index, sourced from the World Bank (linear interpolation and forward/backward filling to fill for many missing years)
jordan_gini <- data.frame(
  year = 1999:2019,
  rate = c(37.7, 37.7, 37.7, 37.7, 37.2, 36.7, 36.2, 35.7, 35.2, 34.7, 34.2, 33.7, 33.7, 33.7, 33.7, 33.7, 33.7, 33.7, 33.7, 33.7, 33.7) * 0.01
)

# Palestine's Gini Index, sourced from the World Bank (linear interpolation and forward/backward filling to fill for many missing years)
palestine_gini <- data.frame(
  year = 1996:2019,
  rate = c(35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35.1, 35, 34.90, 34.66, 34.42, 34.18, 33.94, 33.7, 33.7, 33.7, 33.7) * 0.01
)