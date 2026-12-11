---
title: LimeSeed
---

# LimeSeed

**Author, review, and deploy LimeSurvey questionnaires from YAML or R.**

LimeSeed is an R package for keeping a survey definition in a readable,
version-controllable **seed** rather than maintaining every question by hand in
the web interface. Compile the seed to a LimeSurvey TSV for manual import, or
send it to a server through the RemoteControl 2 API. You can also generate a
codebook and inspect filter dependencies before inviting participants.

## A survey starts with a seed

A seed contains survey `settings`, the `structure` with groups and questions, 
and optionally `quota` definitions. It can be one YAML file, separate YAML 
component files, or an R list. Save this example as `survey.yml`:

```yaml
settings:
  language: en
  titles: Work attitudes

structure:
  work:
    groupOptions:
      titles: Your work
    Satisfied:
      type: radio
      questionTexts: Are you satisfied with your work?
      mandatory: 'Y'
      answerOptions:
        A1: 'Yes'
        A2: 'No'
    Improve:
      type: long text
      questionTexts: What could be improved?
      relevance: "Satisfied == 'A2'"
```

`work` groups the questions; `Satisfied` and `Improve` are question codes.
Answer codes such as `A2`, rather than their displayed labels, are used in
relevance expressions. The follow-up is shown when the respondent selects 'No'.

See [YAML syntax basics](yaml-basics.html), 
[survey structure](articles/yaml-survey-structure.html), and
[filter logic](articles/relevance-and-filter-logic.html) for details.

## The modular functions framework

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="man/figures/pipeline_dark.png">
  <img src="man/figures/pipeline_light.png" alt="Workflow showing nested seed-to-codebook, TSV export and deployment wrappers, plus TSV import back to a seed.">
</picture>

The nested boxes show convenience wrappers around the underlying functions:

1. `load_seed()` reads the input, `validate_seed()` checks it, and
   `build_lsdf()` compiles it into a LimeSurvey data frame.
2. `seed_to_tsv()` runs those steps and `write_lsdf()` to produce a TSV.
   `seed_to_ls()` uses that workflow and the same TSV deployment machinery as
   `tsv_to_ls()` to deploy it.
3. `seed_to_codebook()` validates and builds a seed, then calls
   `render_codebook()`. The latter also accepts an existing TSV or compiled data
   frame. Both export and deployment wrappers can produce a codebook as well.
4. `tsv_to_seed()` converts a LimeSurvey structure TSV back to an editable
   seed. Review transformed survey files: not every feature necessarily round-trips.

Use the wrappers for quick deployment, or call the functions separately to inspect or
modify intermediate data. `validate_seed()` returns an issues table, **not**
the seed; validate first and then pass the original seed to `build_lsdf()`.

## Try it

Install from GitHub and load the package:

```r
pak::pak("StefanMunnes/LimeSeed")
library(LimeSeed)
```

With `survey.yml` from above in your working directory:

```r
validate_seed("survey.yml")
seed_to_tsv("survey.yml", "survey.tsv", test = TRUE)
seed_to_codebook("survey.yml", "codebook.html")
```

The TSV is a **test** version, not the production questionnaire. Test mode
reveals hidden questions and relaxes mandatory questions; review the survey in
LimeSurvey before collecting data. Codebook rendering requires Quarto.

## Deploy to LimeSurvey

Enable JSON-RPC in the server's RemoteControl 2 settings and use an account with
appropriate survey permissions. Store credentials outside the seed and source
control, for example in environment variables supplied by your environment:

```r
Sys.setenv(
  LIMESURVEY_URL = "https://limesurvey.example.org",
  LIMESURVEY_USER = "deploy",
  LIMESURVEY_PASSWORD = "..." # Supply securely; do not commit a real password.
)

seed_to_ls("survey.yml", open_ls = TRUE)
```

Omit `sid` or set `sid: null` in the `settings` section for the first deployment. By default the
assigned ID is written back to the YAML settings file. Later deployments using
an existing ID require confirmation and **delete and recreate** that survey:
responses, participants, and other server-side state must be treated as lost.
Back up data first, if necessary.
`test = TRUE` is the deployment default; use `test = FALSE` for production.

See [deployment](articles/deploy-to-limesurvey.html) and
[safe replacement](articles/survey-ids-and-safe-replacement.html).

## Explore further

- [Create your first survey](articles/getting-started.html) and
  [generate templates](articles/generate-templates.html).
- [Discover question types and options](articles/discover-settings-types-and-options.html),
  [translate surveys](articles/multilingual-surveys.html), and
  [define quotas](articles/quotas.html).
- [Inspect](articles/inspect-filter-dependencies.html) or
  [visualize](articles/visualize-filter-flows.html) relevance dependencies.
- [Import a structure TSV](articles/import-existing-tsv.html) or browse the
  [function reference](reference/index.html).
