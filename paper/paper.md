---
title: "r4lineups: Statistical Inference on Lineup Fairness"
tags:
  - R
  - eyewitness identification
  - lineup fairness
  - signal detection theory
  - forensic psychology
authors:
  - name: Colin G. Tredoux
    orcid: 0000-0002-9653-786X
    affiliation: 1
    corresponding: true
  - name: Tamsyn M. Naylor
    affiliation: 1
affiliations:
  - name: Department of Psychology, University of Cape Town, South Africa
    index: 1
date: 2 November 2026
bibliography: paper.bib
---

# Summary

In eyewitness lineups, a police officer asks a witness to decide whether a
person seen during an event is present among a set of alternatives, and to
identify that person if present. The evidential value of a lineup
depends not only on whether a suspect is chosen, but also on whether the
suspect stands out, whether the fillers are plausible alternatives, and how
accuracy changes with confidence and response time. These questions have
generated distinct traditions of lineup-fairness measurement, confidence-based
analysis, and models of lineup decisions [@wells1979; @wells1980;
@malpass1981; @tredoux1998; @mickes2012].

`r4lineups` is an R package that brings those traditions into one collection.
It provides classical and modern measures of lineup fairness,
bootstrap and Bayesian uncertainty summaries, ROC/CAC/RAC and full-ROC
analyses, calibration and evidential measures, signal-detection and
two-high-threshold models, the Multi-$d'$ framework, simulation and power tools, and optional face-similarity and
lineup-memory-model workflows. An interactive application covers most of
these analyses and runs in a web browser without installation. The intended
users are eyewitness researchers, forensic psychologists, students, and applied
analysts.

# Statement of need

Mock-witness assessments and eyewitness experiments produce different but
related data. Mock witnesses who did not see the perpetrator choose the lineup
member who best matches a description; uneven choices indicate that some
members are more plausible than others. Both lineup bias and lineup effective
size are traditionally computed from mock-witness choices. Eyewitness
experiments instead compare
target-present and target-absent decisions, often with confidence and response
time, although eyewitness data can also support estimates of lineup fairness
[@fitzgerald2023]. Lee and Penrod, for example, proposed the difference
between the z-transformed rates at which witnesses choose the innocent suspect
and the fillers from target-absent lineups as a resultant index of lineup bias
[@lee2019]. Analysts therefore need both lineup-construction
measures---including suspect-selection proportion, foil bias, functional size,
Malpass's effective size, and Tredoux's effective size---and measures of
identification performance and evidential value [@doob1973; @wells1979; @malpass1981; @tredoux1998].

Before `r4lineups`, these computations were commonly distributed across
article supplements, small bespoke scripts, and general statistical packages.
That fragmentation made input conventions, denominators, base-rate
assumptions, continuity corrections, and uncertainty procedures difficult to
audit consistently. `r4lineups` supplies lineup-specific validation and common
data conventions together with worked examples. Version 2.3.0 is a major
extension of the original package, first released on CRAN as version 0.1.1 in
2018 [@r4lineups].

# State of the field

General R tools such as `boot` [@boot] provide important computational
infrastructure, but do not encode eyewitness response categories or estimands.
The R package `fullROC` focuses on full receiver operating characteristic curves
using suspect, filler, and rejection responses [@yang2023]. The Python package
`pyWitness` provides a broad eyewitness-analysis toolkit, including
confidence-based signal-detection models [@mickes2024].

`r4lineups` occupies a complementary position. It combines mock-witness
fairness inference, confidence-based evidential analysis, Bayesian summaries,
model-based analyses, simulation, and reporting in an R-native interface. It
does not duplicate the established Python likelihood/model-fitting engine.
Instead, its optional `fit_lineup_models()` bridge calls a pinned pyWitness
revision and returns R-native objects. The Independent Observations,
Ensemble, and Integration models compared by @wixted2018 can therefore be
examined from R while remaining comparable with the reference implementation
[@mickes2024]. A separate function, `fit_max_sdt()`, fits a narrower model: a single-criterion, aggregate, equal-variance version of the Independent Observations model, not the complete confidence-based model of @wixted2018.

# Software design

The core design separates two input families. Fairness functions accept "lineup
choice vectors" or "lineup tables". Confidence-based functions use trial-level data with
`target_present`, `identification`, and `confidence`, with optional fields such
as response time and experimental condition. Analysis wrappers return
structured S3 objects with `print()`, `summary()`, and `plot()` methods, making
assumptions and derived quantities inspectable while supporting normal R
workflows. Two helpers make data coding explicit: `lineup_table()` tabulates
choices over every lineup position, so that members nobody chose remain
visible, and `classify_lineup_choices()` derives suspect, filler, and rejection
responses from the chosen position and the suspect's position.

The package favours R-native calculations for its statistical core and makes
external systems explicit. Face embeddings and the pyWitness bridge require
separately managed Python environments; neither is initialised or installed
when the package loads or during CRAN checks. Results from the lineup-model
bridge contain extracted R tables rather than live Python objects, so saved
analyses remain readable without an active Python session. This design trades
some installation convenience for reproducibility and a clear
boundary between package code and external models.

We built the interactive application from modules that call only exported
package functions, so that every number it reports can be reproduced in R.
Confidence-based data are loaded once, with the nominal lineup size and any
grouping variable used for comparisons, and bootstrap and posterior analyses
run on request with a user-supplied seed. The application is installed with
the package and also runs entirely in the browser through WebAssembly, from
the package website. In the browser version, mock-witness and experimental
data stay on the user's computer, an important safeguard when the data come
from police casework.

There are sixteen vignettes, and these provide the methodological detail that users will need.
They cover fairness and diagnosticity, Bayesian inference,
ROC/CAC/RAC and full ROC, calibration and decision measures, expected
information gain and error-rate ranges, Winter's two-high-threshold model,
summary and regression-based signal-detection methods, the Multi-$d'$, mSDT and
lineup-memory models, simulation and power, and optional face similarity.
Validation of selected methods combines published definitions, independent
hand calculations, invariance identities, numerical integration and simulation
recovery. The lineup-memory bridge also checks its interface against a pinned
pyWitness revision [@mickes2024]. A statistical audit by the authors, assisted
by OpenAI Codex, records the conditions examined, evidence gaps and limitations
of approximate inference; selected counterexamples are retained as regression
tests. The pyWitness bridge applies
a per-fit correction to the pinned engine's rejection-cell variance denominators
so its default objective is consistently Pearson chi-squared, without modifying
the installed Python environment; an option reproduces the engine's own
objective for comparison with published fits.

# Research impact statement

Tredoux and Naylor jointly designed and developed the original `r4lineups`
package. Since its release on CRAN in July 2018, at least seven peer-reviewed
articles by researchers outside the development team have cited the software.
For example, @palu2024 used `r4lineups` to calculate Tredoux's $E$ from
identifications made when the target was absent. They then used the resulting
effective lineup sizes to estimate how often witnesses would have selected
an innocent suspect. Other applications include studies of pre-event
instructions and face recognition [@baldassari2023; @ramey2025], eyewitness
decision processes [@mansour2024; @mansour2025], and how witnesses express
confidence [@pennekampLexicon2026; @pennekampOrder2026].

Conversations with users at conferences prompted us to add
`ppv_range_by_confidence()` to the package. For each confidence level,
researchers can now compare estimates of positive predictive value obtained
using nominal lineup size, effective lineup size, or no correction
[@fitzgerald2023]. This comparison shows how sensitive the estimated
probability of a correct identification is to assumptions about the risk
of selecting an innocent suspect.

The [RStudio CRAN mirror](https://cranlogs.r-pkg.org/downloads/total/2018-07-18:2026-12-21/r4lineups)
recorded 24,638 downloads from 18 July 2018 through 21 December 2026,
including 23,529 before the release of version 2.3.0 on 2 November 2026.
These counts include repeat downloads and may include automated installations.

# AI usage disclosure

Generative AI tools were used in developing the software, its documentation
and this paper: Anthropic Claude (Sonnet 4 and 5; Opus 4.6, 4.8 and 5.5) and
OpenAI Codex with GPT-5-family models (including GPT-5.5 and GPT-5.6 Sol) and
GPT-6.1 Sol. In the software, they generated and refactored code, including the
interactive application, scaffolded tests, and assisted with code review,
debugging and package-check remediation. They were used to assist with drafting documentation and
vignettes. They helped draft this paper under close control by the authors,
and checked its language for spelling and grammatical issues. The statistical audit described above was conducted
by the authors with assistance from OpenAI Codex (GPT-6.1 Sol).

The authors made the statistical and software-design decisions. Colin Tredoux
thoroughly reviewed, modified and validated all AI-generated content. Tamsyn
Naylor programmed much of the original package and has maintained it. The
authors retain full responsibility for accuracy, originality, licensing and
scholarly claims.

# Acknowledgements

We gratefully acknowledge the many researchers whose publications provide the
computational foundations implemented in `r4lineups`, including work on lineup
fairness, confidence-based analysis, evidential measures, and models of lineup
memory [@smith2020; @starns2023; @fitzgerald2023; @winter2022; @wixted2018].
Errors in translating that published work into package code remain the
responsibility of the package authors and may be reported through the
[GitHub issue tracker](https://github.com/CGTZA2/r4lineups/issues).

This work was supported in part by incentive grants from the National Research
Foundation of South Africa awarded to Colin G. Tredoux during 2016--2026
(maximum value approximately US$2,000). The funder had no role in the
software's design, development, validation, manuscript preparation, or the
decision to submit. The authors declare no conflicts of interest.

# References
