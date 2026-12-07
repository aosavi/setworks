# Setworks

Setworks are networks of complex set intersections. Setworks are set visualizations that scale. Read the [preprint](https://doi.org/10.31234/osf.io/kj7vg) if you'd like to know more.

Setworks do not depend on a particular programming language. Grab a pen and paper, or a sophisticated package dedicated to graphs in the language of your choice.

The [Shiny app](https://aosavi-setworks.share.connect.posit.cloud/) demonstrates setworks in [R](https://www.r-project.org/), powered by [ggraph](https://ggraph.data-imaginist.com/). See [what's new in v0.2](shiny/NEWS.md).

To run the app locally, download this repository and run `shiny::runApp("shiny")` in R. See [shiny/README.md](shiny/README.md) for the required packages.

## Contribute

Suggestions are welcome. Also, feel free to share examples of great setworks, or packages (in any language) that work well with setworks. If you create a [reprex](https://stackoverflow.com/help/minimal-reproducible-example) and share it on [gist](https://gist.github.com/), I'll post it here.

## Cite

If you use setworks, please cite:

Savi, A. O. (2021). _Setworks: Networks of complex set intersections._ PsyArXiv. [https://doi.org/10.31234/osf.io/kj7vg](https://doi.org/10.31234/osf.io/kj7vg)

## Alternative Approaches

Setworks may not suit your specific needs. Here is a list of alternative approaches to visualizing large numbers of intersections.

- UpSet ([website](https://jku-vds-lab.at/tools/upset/), [web app](https://vcg.github.io/upset/), [shiny app](https://gehlenborglab.shinyapps.io/upsetr/))
