# Interactive parallel coordinate plots

``` r

library(ggpcp)
```

Hover over the plot below, observations under the cursor will highlight,
while all other observations will be dimmed.

``` r

library(plotly)
data(flea, package = "GGally")
flea_pcp <- flea %>%
  pcp_select(species, 2:7, species) %>%
  pcp_scale(method="uniminmax") %>%
  pcp_arrange()
flea_plotly <- highlight_key(flea_pcp, ~pcp_id)
p <- flea_plotly  |>
  ggplot(aes_pcp()) +
  geom_pcp_axes() +
  geom_pcp(aes(colour = species, label = pcp_id))

pp <- ggplotly(p, tooltip = "hovertext")
pp |> pcp_hover()
```
