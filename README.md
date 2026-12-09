## Narrow climatic niche breadth and smaller body size increase extinction risk across vertebrates on a tropical island

### Vimukthi R. Gunasekera, Rukmal Rathnayake, Mayuri R. Wijesinghe

### [![DOI](https://img.shields.io/badge/DOI-10.5281%2Fzenodo.22924897-blue.svg)](https://doi.org/10.5281/zenodo.22924897)
__________________________________________________________________________________________________________________________________________

## Abstract
Few studies have focused on assessing the role of intrinsic traits in determining extinction risks in tropical species. Sri Lanka, a small tropical island, is a biodiversity hotspot that contains a relatively large number of species, many of which are endemic. A large proportion of these species is threatened with extinction. In this study, we determine the influence of two traits, body size and realized climatic niche breadth, on the risks of extinction of several faunal taxa covering vertebrates and invertebrates. Body length was used as an indicator of body size, and the number of bioclimatic zones in the country used by a given species was taken as a proxy for climatic niche breadth. Only native species were considered in the analysis. We adopted the generalized linear (or mixed-effects) models under the binomial family to characterize relationships using the two traits as fixed effects. We found a significant effect of climatic niche breadth on the extinction risk for all the classes considered, where species with larger niche breadth showed a lower probability of being threatened. For reptiles and freshwater fish, we found that smaller species have a higher probability of being threatened.  We also provide plausible explanations for the observed trends. These findings could be made use of to prioritize conservation efforts in a developing country such as Sri Lanka, where resources for conservation initiatives are limited.

## Repository Directory

### code 
  * [01_Analysis.R](./code/01_Analysis.R). This script conduct the statistical analysis to determine how the body size and the realized climatic niche breadth relate to the extinction risk of vertebrates in Sri Lanka. This script also do the figures for the manuscript. 
### data

   * [Birds.csv](./data/Birds.csv) Table representing the species belongs to the resident birds in Sri Lanka.

     
| column | meaning |
|--------|---------|
| Family | Family of the species |
| SCIENTIFIC NAME | scientific name of the species |
| NCS 2021 | National conservation status of the species according to the [MoE, 2021](https://www.scribd.com/document/946707834/National-Birds-Red-List-Book) |
| HV_Length | Head-to-vent length of the species (Warakagoda et al., 2012) |
| distribution score | Number of zones where the particular species occurs in Sri Lanka as a proxy for the realized climatic niche of the species |


   * [Fish.csv](./data/Fish.csv) Table representing the species belongs to the fish in Sri Lanka.


| column | meaning |
|--------|---------|
| Family | Family of the species |
| Species | scientific name of the species |
| NCS 2020 | National conservation status of the species according to the [Goonatilake et al., 2020](https://www.researchgate.net/publication/340023647_The_National_Red_List_of_Sri_Lanka_Assessment_of_the_Threat_Status_of_the_Freshwater_Fishes_of_Sri_Lanka_2020) |
| body size  | body size of the species (Ramani Shirantha 2021) |
| no of zones | Number of zones where the particular species occurs in Sri Lanka as a proxy for the realized climatic niche of the species |

   * [Frog.csv](./data/Frog.csv) Table representing the species belongs to the frogs and toads in Sri Lanka.


| column | meaning |
|--------|---------|
| Family | Family of the species |
| Scientific Name | scientific name of the species |
| NCS 2012 | National conservation status of the species according to the [MoE, 2012](https://www.cea.lk/web/images/pdf/redlist2012.pdf) |
| Body Size | Head-to-vent length of the species (Silva et al. 2022) |
| No of zones | Number of zones where the particular species occurs in Sri Lanka as a proxy for the realized climatic niche of the species |
  
   * [Mammals.csv](./data/Mammals.csv) Table representing the species belongs to the terrestrial mammals in Sri Lanka.


| column | meaning |
|--------|---------|
| Family | Family of the species |
| Scientific Name | scientific name of the species |
| NCS 2012 | National conservation status of the species according to the [MoE, 2012](https://www.cea.lk/web/images/pdf/redlist2012.pdf) |
| body size | Head-to-vent length of the species (Kotagama et al., 2019) |
| wingspan | Wingspan of the bat species |
| no of zone | Number of zones where the particular species occurs in Sri Lanka as a proxy for the realized climatic niche of the species |

   * [Reptiles.csv](./data/Reptiles.csv). Table representing the species belongs to the reptiles except the snakes in Sri Lanka.


| column | meaning |
|--------|---------|
| Family | Family of the species |
| Scientific Name | scientific name of the species |
| NCS.2012 | National conservation status of the species according to the [MoE, 2012](https://www.cea.lk/web/images/pdf/redlist2012.pdf) |
| Body Size | Head-to-tail length of the species (Silva & Ukuwela, 2017) |
| Zone Score | Number of zones where the particular species occurs in Sri Lanka as a proxy for the realized climatic niche of the species |


   * [Snakes.csv](./data/Snakes.csv). Table representing the species belongs to the snakes in Sri Lanka.


| column | meaning |
|--------|---------|
| Family | Family of the species |
| Scientific Name | scientific name of the species |
| NCS.2012 | National conservation status of the species according to the [MoE, 2012](https://www.cea.lk/web/images/pdf/redlist2012.pdf) |
| Body Size | Head-to-tail length of the species (Somaweera et al., 2023) |
| no.of.zone | Number of zones where the particular species occurs in Sri Lanka as a proxy for the realized climatic niche of the species |

### Figures

  * [Figure_1.jpg](./Figures/Figure_1.jpg) Figure 1
  * [Figure_2.png](./Figures/Figure_2.png) Figure 2
---


### Body-size-Climatic-niche-breadth-on-extinction-risk-.Rproj

R Project for organizing/accessing data and code in RStudio IDE

### References

1. Goonatilake, S., Fernando, M., Kotagama, O., Perera, N.,
   Vidanage, S., Weerakoon, D., and Máiz-Tomé, L. (2020).
   *The National Red List of Sri Lanka: Assessment of the
   Threat Status of the Freshwater Fishes of Sri Lanka.*

2. Kotagama, S., Goonatilake, S. d. A., and Ratnavira, G. (2019).
   *Pictorial Pocket Guide to the Mammals of Sri Lanka.*
   4th ed. Department of Zoology and Environmental Sciences,
   University of Colombo, Sri Lanka.

3. Ministry of Environment (MoE). (2012).
   *The National Red List 2012 of Sri Lanka: Conservation
   Status of the Fauna and Flora.*
   Ministry of Environment, Colombo, Sri Lanka.

4. Ministry of Environment (MoE). (2021).
   *The National Red List 2021: Conservation Status of
   the Birds of Sri Lanka.*
   Biodiversity Secretariat, Ministry of Environment,
   Battaramulla, Sri Lanka.

5. Ramani Shirantha, R. R. A. (2021).
   *A Field Guide to the Fishes in Freshwaters of Sri Lanka.*
   Department of Wildlife Conservation, Colombo, Sri Lanka.

6. Silva, A., and Ukuwela, K. (2017).
   *A Naturalist’s Guide to the Reptiles of Sri Lanka.*
   John Beaufoy Publishing.

7. Silva, A., Ukuwela, K., and Chathuranga, D. (2022).
   *A Photographic Field Guide to the Amphibians of Sri Lanka.*
   John Beaufoy Publishing.

8. Somaweera, R., Wijayasekara, S., and Bandara, S. (2023).
   *ශ්‍රී ලංකාවේ සර්පයින්.*
   2nd ed. National Library, Sri Lanka.

9. Warakagoda, D., Inskipp, C., Inskipp, T., and Grimmett, R.
   (2012). *Birds of Sri Lanka.*
   Christopher Helm, an imprint of Bloomsbury Publishing,
   London, UK.
