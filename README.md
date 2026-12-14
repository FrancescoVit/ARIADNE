# ARIADNE – shARed mInotAur Database exploratioN Environment

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.14244122.svg)](https://doi.org/10.5281/zenodo.14244122)

**ARIADNE** is an R Shiny application for exploring European soil biodiversity data harmonised
in the MINOTAUR project (EJP SOIL), and for assisting in the implementation of the EU Soil
Monitoring Law (SML, Directive (EU) 2025/2360).

👉 **[Open the app](https://rg7u3g-francesco0vitali.shinyapps.io/ariadne/)** · 📖 **[User guide (wiki)](https://github.com/FrancescoVit/ARIADNE/wiki)** · 💬 **[Feedback and bug reports](https://github.com/FrancescoVit/ARIADNE/issues)**

## What you can do with ARIADNE

The app has two sections.

### MINOTAUR database
- **Overview** – filter the records by land use, management, country and biota group, and see
  how many records are selected, where they are on a map, and how they split by Member State.
- **Analysis** – biodiversity and ecological indices for the selected records, for five biota
  groups: bacteria, fungi, microfauna, mesofauna and macrofauna.

### Soil Monitoring Law
- **Overview** – background on the Directive, the Annex I soil descriptors and their criteria,
  a summary of existing national legislation addressing each descriptor, and a profile card
  for each Member State.
- **Scenario Testing** – define and compare sets of national thresholds ("scenarios") and test
  them on soil samples: upload your own data with the
  [CSV template](www/sml_scenario_template.csv), or use the current MINOTAUR selection. Samples
  are classified as healthy or unhealthy for each descriptor, by sample or by category, with
  the distance of unhealthy samples from each threshold.

## How to cite

Please cite the software through its Zenodo DOI, which always points to the latest version:
[10.5281/zenodo.14244122](https://doi.org/10.5281/zenodo.14244122). Each
[release](https://github.com/FrancescoVit/ARIADNE/releases) also has its own DOI, listed on
the Zenodo page.

## Authors

Francesco Vitali¹, Stefano Mocali¹, Sara Del Duca¹, Elena Tondini¹, Irene Criscuoli²,
Vivianne Koyao-Yayende³, Antonio Bispo³, Mario Adam³, Rajasekaran Murugan⁴

1. Research Centre for Agriculture and Environment, Council for Agricultural Research and
   Economics (CREA-AA), Italy
2. Research Centre for Agricultural Policies and Bioeconomy, Council for Agricultural Research
   and Economics (CREA-PB), Italy
3. National Research Institute for Agriculture, Food and Environment (INRAE), France
4. BOKU University, Austria

Contact: francesco.vitali@crea.gov.it

## Funding

Developed within the [MINOTAUR project](https://projects.au.dk/ejpsoil/soil-research/minotaur)
of the EJP SOIL programme.

## License

Released under the [MIT License](LICENSE). The licence covers the app's code only: the MINOTAUR
data are not part of this repository.
