# مرصد العقار السعودي | Saudi Real Estate Observatory

🔗 **Live App:** [https://runupw-0-0.shinyapps.io/saudi-aqar/](https://runupw-0-0.shinyapps.io/saudi-aqar/)

<img width="1882" height="906" alt="image" src="https://github.com/user-attachments/assets/f36bc78e-1f3d-44d3-a3ad-f23e513a78f4" />
<img width="1662" height="911" alt="image" src="https://github.com/user-attachments/assets/4f06c296-9fda-4b28-85ad-ae7baac6ad64" />
<img width="1726" height="906" alt="image" src="https://github.com/user-attachments/assets/760532a1-3900-4d66-b7ac-3c47a337f57d" />


An Arabic and English R Shiny app that helps you work out where you can afford to live in Saudi Arabia, and whether an asking price makes sense.

---

## Why I built it

Anyone looking for a home ends up with the same questions. Which districts fit my salary? Is this villa overpriced? Is the district next door any cheaper?

Listing sites show you thousands of ads, but they leave the comparing to you. I wanted to turn those ads into answers.

## What you can do

*   **Where can my salary take me?**
    Enter your salary and the share you're comfortable spending on housing, plus your financing details if you're buying. You get an approximate budget and the districts that fit it, for buying or renting.
*   **Is this price fair?**
    Pick a city, district, property type and size. The app gives a price range rather than a single number. Add the asking price and a meter shows whether it falls below, inside or above that range, with similar listings from the same district.
*   **Explore the map**
    A heat map of price per square metre, by district or by individual listing. Click a district to see its profile and where it ranks in its city.
*   **Compare districts**
    Put up to three side by side: price per m², median price, area, rent and number of listings.
*   **Read the market**
    Cities ranked by price per m², an indicative villa rental yield, and a plain account of how accurate the model is.

## The data

Three public datasets: sale listings, apartment listings and rental listings.

| | |
|---|---|
| Raw records | 6,895 |
| Duplicates removed | 2,649 |
| Incomplete or implausible records removed | 38 |
| Clean records | 4,208 (2,820 sale, 1,388 rent) |

The messiest part was district names. Some files wrote them in Arabic and others in English, with different spellings for the same place. I mapped them to one Arabic and one English name each, so a district shows up once, in the language you're reading.

Most of the duplicates were rows copied exactly, mainly in the rental file.

## The model

A quantile random forest (`ranger`) predicts the price per square metre. Its inputs include size, rooms, property type, city, the district's price level and its position. Rentals also use property age and features such as furnishing and air conditioning.

The range you see runs from the 25th to the 75th percentile of the model's estimates.

Tested with 5-fold cross-validation, on records the model had not trained on:

| | Sale | Rent |
|---|---|---|
| Median error | about 14% | about 17% |
| Median error using the district average alone | about 18% | about 25% |

The district's price level is calculated from the training folds only, so the test records don't leak into their own estimate.

## Limitations

- These are asking prices, not completed deals.
- It's a snapshot, so it says nothing about where prices are heading.
- Rental data covers four cities only.
- Rent estimates are less accurate than sale estimates.
- Finishing quality is not captured.
- The salary calculator is a guide, not a financing offer.

## Built with

R, Shiny, bslib, dplyr, ranger, plotly, leaflet and DT.

## Run it locally

```r
install.packages(c("shiny", "bslib", "dplyr", "readr", "stringr",
                   "ranger", "plotly", "leaflet", "DT", "jsonlite"))

shiny::runApp()   # uses the prepared aqar_bundle.rds
```

To rebuild the bundle from scratch, add the three CSV files
(`saudi-real-estate-listings.csv`, `saudi-apartments.csv`, `SA_Aqar.csv`)
and run `source("prep_data.R")`. They are not included here because the
rental file contains advertisers' phone numbers.

## License

The code is released under the MIT License. The listing data comes from
third-party public datasets and remains subject to their own terms.
