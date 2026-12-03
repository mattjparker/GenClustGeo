# Data on Glasgow's self reported bad health

Data on self-reported poor health for the $N=786$ Data Zones from across Glasgow from the 2022 census is contained in the dataset `glasgow.data.RData`. The data was obtained from :<https://www.scotlandscensus.gov.uk/>. The dataset contains the following variables.

- `DZCode` - The code for each Data Zone.

- `DZName` - The name of each Data Zone.

- `Observed.BVB` - The number of observed cases of individuals living with poor ("Bad" or "Very Bad") health in a given Data Zone.

- `Expected.BVB` - The number of expected cases of individuals living with either "Bad" or "Very Bad" health accounting for age-sex demographics which is computed using indirect standardization with national data being used as the reference population.

- `SPR.BVB` - The standerdised prevalence ratio (SPR) which is computed as `Observed.BVB/Expected.BVB` and gives an estimate of the age-sex adjusted risk of poor health for a given Data Zone.
