
# SafeTravels <img src="man/figures/logo.png" align="right" height="139" />

The goal of **SafeTravels** is to provide tools for generating
pedestrian and cyclist routes in Tel Aviv that maximize proximity to
emergency shelters. In the event of a rocket alert, a person following a
SafeTravels route is designed to never be far from the nearest available
shelter.

> ### **⚠️ IMPORTANT: Safety & Liability Disclaimer**
>
> This tool is for **informational purposes only**. It uses algorithmic
> approximations of “safe” paths based on static shelter data.  
> \* **Real-time risks:** Does not account for active threats or road
> closures.  
> \* **Authority:** Always prioritize instructions from the Home Front
> Command.  
> \* **Liability:** The author assumes no responsibility for injuries or
> damages.  

## Installation

You can install the development version of SafeTravels from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("camillebordes/SafeTravels")
```

  

## Quick Start

SafeTravels offers three distinct ways to calculate a safe path. Here is
a minimal example using the Euclidean Distance (Option 1) method.

``` r
library(SafeTravels)
library(sf)
```

    ## Warning: package 'sf' was built under R version 4.3.3

The package provides three methods:  

Option 1: Euclidean Speed & quick estimates `best_route_euclidean()`  
Option 2: Constrained Dijkstra Real street-network
`precision  best_route_paths()`  
Option 3: Shelter Hopping Smooth, navigable routes
`route_coverage_hoping()`  
  

## Features

**OSM Integration**: Automatically fetch street networks and shelter
locations via OpenStreetMap.  
**Custom Shelters**: Easily add private or newly discovered shelters
using `revise_route_coverage_paths()`.  
**Network Analysis**: Uses `dodgr` and `tidygraph` for high-performance
routing over real urban fabric.  
  

## Feedback and Contributions

We hope you find **SafeTravels** useful!  
**Bug Reports**: Please open an issue on our GitHub Issues page.  
**Contributions**: Pull requests are welcome. See `CONTRIBUTING.md` for
guidelines.  
  
