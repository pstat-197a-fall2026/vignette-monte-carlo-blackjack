# vignette-monte-carlo-blackjack
Vignette on Monte Carlo methods for estimation and optimization with applications to blackjack strategy.

## Contributors
- Anika Achary	
- Elijah Gabriel Ret	
- Kendrick Lam	
- Ryan Au	
- Sophia Leng

## Vignette Abstract
This vignette provides an introduction to Monte Carlo methods, including the motivation for using these techniques, the methodology behind these methods, and its potential use cases.
We specifically focus on two common use cases of Monte Carlo methods: estimation and optimization.
Our estimation example focuses on approximating the house edge over the player in blackjack through repeated sampling with a fixed policy. 
Our optimization example focuses on deriving the best policy by determining the immediate best action for the player given the cards currently in play. 
By the end of this vignette, readers should be able to identify the strengths and weaknesses of using Monte Carlo methods, how to implement them, and where they can be expanded on. 

## Repository Contents

```
root directory
|-- scripts
    |-- example1.Rmd                      # Example 1 Work
    |-- example2.ipynb                    # Example 2 Work
    |-- vignette-script.R                 # All code used in the vignette
|-- writeups
    |-- vignette_files                    # Files used in vignette rendering
        |-- example_1_simulation.rda      # Saved example 1 results for time
        |-- example_2_simulation.rda      # Saved example 2 results for time
        |-- figure-html
        |-- figure-pdf
        |-- hit-stand.png                 # Hit-stand chart
        |-- libs
    |-- vignette.html
    |-- vignette.qmd                        
|-- .gitignore
|-- LICENSE
|-- README.md
|-- vignette-monte-carlo-blackjack.Rproj
```

# Reference List
- Sutton, Richard S., and Andrew G. Barto. Reinforcement Learning: An Introduction. 2nd ed., The MIT Press, 2018, pp. 113-142
- Raychaudhuri, Samik. “Introduction to Monte Carlo Simulation.” 2008 Winter Simulation Conference, 2008, pp. 91–100, https://doi.org/10.1109/WSC.2008.4736059.
- Robert, Christian P., and George Casella. Monte Carlo Statistical Methods. 2nd ed., Springer, 2004