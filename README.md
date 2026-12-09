# LimeSeed <img src="man/figures/logo.svg" align="right" height="120" />

**Author, validate, and deploy LimeSurvey questionnaires from YAML.**

LimeSeed is an R package that lets you define surveys as human-readable YAML
files and deploy them directly to your hosted [LimeSurvey](https://www.limesurvey.org)
via API. TSV export is available as a backup for
manual imports, review, and archival workflows.

Avoid tedious and error-prone manual clicking through the web interface. Edit your survey in your preferred coding environment, collaborate with colleagues, and share and publish it seamlessly.

--- 

## Core Concept: Seed

At the heart of LimeSeed is the **seed** — a structured survey definition that fully describes your questionnaire in a simple and clean format.

A seed can come in multiple forms:

- **single YAML file** → with settings, structure, optional quota
- **multiple YAML files** → for settings, structure, optional quota
- **R list** → create manually or programmatically

Every seed input is normalized into a consistent internal structure that can be modfied, validated, and reused.

YAML is used as the primary format because it combines **readability** with **structure**. It is concise and easy to review, yet expressive enough to represent complex survey logic. At the same time, it integrates naturally with R, allowing a smooth transition between static files and programmatic workflows.

This makes the seed a powerful abstraction:

- **Readable** → clear, concise, and easy to maintain
- **Flexible** → works both as static files and dynamic R objects
- **Portable** → independent of the LimeSurvey interface
- **Reproducible** → version-control friendly and deterministic

Because the seed is just data, you can:

- adjust survey logic or content dynamically
- reuse and combine survey components
- generate multiple survey variants
- integrate survey generation into data pipelines

---

## Seed Structure: YAML



---

## Pipeline

LimeSeed validates and compiles a seed before deployment. The normal route is
direct API deployment; the TSV route remains available when an installation
does not expose the API or when a manual import file is required.

1. **Load & validate** – `load_seed()` and `validate_seed()` normalize and
   check YAML files, YAML folders, and R lists.
2. **Build** – `build_lsdf()` compiles the validated seed into LimeSurvey TSV
   rows.
3. **Deploy or export** – `seed_to_ls()` sends the built TSV directly to
   LimeSurvey. `seed_to_tsv()` writes the same TSV to disk for manual import.

```mermaid
flowchart LR

    %% ── Inputs ─────────────────────────────
    A(["YAML file(s)"])
    B(["R List"])

    A --> C
    B --> C


    %% ── Build ──────────────────────────────
    subgraph C["Build survey"]
        direction LR

        D["validate_seed()\n ↪ load_seed()"]
        E["build_lsdf()"]

        D --> E
    end

    %% ── Primary deployment route ───────────
    F["seed_to_ls()\nRemoteControl 2 API"]
    G[(LimeSurvey survey)]

    %% ── Backup TSV route ───────────────────
    H["seed_to_tsv()\nwrite_lsdf()"]
    I[[survey.tsv]]
    J[(Manual LimeSurvey import)]

    C --> F --> G
    C -. backup/manual route .-> H --> I --> J

    %% ── Styling ────────────────────────────
    classDef input fill:#e8f5e9,stroke:#2e7d32,stroke-width:2px;
    classDef wrapper fill:#e3f2fd,stroke:#1565c0,stroke-width:2px;
    classDef validate fill:#fff3e0,stroke:#ef6c00,stroke-width:2px;
    classDef build fill:#f3e5f5,stroke:#6a1b9a,stroke-width:2px;
    classDef deploy fill:#e0f2f1,stroke:#00695c,stroke-width:2px;
    classDef backup fill:#fff3e0,stroke:#ef6c00,stroke-width:2px;
    classDef output fill:#fffde7,stroke:#f9a825,stroke-width:2px;
    classDef external fill:#eeeeee,stroke:#616161,stroke-width:2px;

    class A,B input;
    class C wrapper;
    class D validate;
    class E build;
    class F deploy;
    class G,J external;
    class H,I backup;
```

---

## Installation

```r
# Install from GitHub
devtools::install_github("https://github.com/StefanMunnes/LimeSeed")

library(LimeSeed)
```

## Quick Start

### One-liner — YAML seed file directly to LimeSurvey

```r
Sys.setenv(
  LIMESURVEY_URL = "https://limesurvey.example.org",
  LIMESURVEY_USER = "deploy",
  LIMESURVEY_PASSWORD = "..."
)

seed_to_ls("my_survey.yaml")
```

### Step-by-step — modify before deploying

```r
# Stage 1 — load and normalise
seed <- load_seed("my_survey.yaml")

# Stage 2 — manipulate
seed$settings$anonymized <- "N"
seed$structure$Demographics$Age$mandatory <- "Y"
seed <- set_question_options(seed, list(hide_tip = 1, input_size = 4))

# Stage 3 — deploy
seed_to_ls(seed)
```

Use `set_question_options()` to bulk-change question options on the seed before
validation/building. The helper applies each option only to question types that
support it and warns when an option is unknown or a value is invalid. The same
bulk override can be passed directly to the deployment wrapper:

```r
seed_to_ls(
  seed,
  question_options = list(hide_tip = 1, input_size = 4)
)
```

### TSV backup or manual-import route

Use `seed_to_tsv()` when direct API deployment is unavailable, when a survey
must be imported manually, or when you want to keep the exact deployment TSV:

```r
# Standalone TSV export for manual import
seed_to_tsv("my_survey.yaml", "output/my_survey.tsv")

# Deploy and retain the exact TSV used by the API
seed_to_ls("my_survey.yaml", tsv_file = "output/my_survey.tsv")
```

### Programmatic seed — no YAML file needed

A seed can also be defined as a nested R list instead of a YAML file. This can be an easy way for quick testing or simple surveys. One could also use functions to fill the seed.

```r
seed <- list(
  settings = list(
    language = "en",
    titles   = "My Programmatic Survey"
  ),
  structure = list(
    G1 = list(
      Q1 = list(
        type          = "radio",
        questionTexts = "What is your favorite letter?"
        answerOptions = letters[1:10]
      )
    )
  )
)

seed_to_tsv(seed, "output/my_survey.tsv")
```

---

## Seed - YAML Format

A single YAML file as seed has up to three top-level keys:

```yaml
settings:   # Survey-level settings (required)
structure:  # Groups → questions (required)
quota:      # Quota definitions (optional)
```

When working with larger surveys create distinct `settings.yml`, `structure.yml`, and `quota.yml` files and point a folder path at them as seed input.

### Minimal example

```yaml
settings:
  language: 'en'
  titles: 'Customer Satisfaction Survey'

structure:
  Demographics:
    Age:
      type: 'numerical input'
      questionTexts: 'How old are you?'
      mandatory: 'Y'
      min_num_value_n: 18
      max_num_value_n: 99

    Gender:
      type: 'radio'
      questionTexts: 'How do you identify?'
      answerOptions:
        'M': 'Male'
        'F': 'Female'
        'D': 'Diverse'
        'N': 'Prefer not to say'

  Satisfaction:
    OverallRating:
      type: 'array'
      questionTexts: 'Rate the following aspects:'
      subquestions:
        'SQ1': 'Product quality'
        'SQ2': 'Customer service'
        'SQ3': 'Value for money'
      answerOptions:
        1: 'Very poor'
        2: 'Poor'
        3: 'Neutral'
        4: 'Good'
        5: 'Excellent'

    Comments:
      type: 'long text'
      questionTexts: 'Any further comments?'
      relevance: "OverallRating_SQ1 != 5"
```

### Multi-language example

```yaml
settings:
  language: 'en'
  additional_languages: 'de'
  titles:
    en: 'Customer Survey'
    de: 'Kundenbefragung'
  welcomeTexts:
    en: 'Thank you for your participation!'
    de: 'Vielen Dank für Ihre Teilnahme!'

structure:
  G1:
    Q1:
      type: 'radio'
      questionTexts:
        en: 'What is your age group?'
        de: 'Welcher Altersgruppe gehören Sie an?'
      answerOptions:
        A1:
          optionTexts:
            en: 'Under 25'
            de: 'Unter 25'
        A2:
          optionTexts:
            en: '25–44'
            de: '25–44'
        A3:
          optionTexts:
            en: '45 and over'
            de: '45 und älter'
```

### Quota Definitions

Quotas are defined as a top-level `quota:` key in your YAML or seed.

```yaml
quota:
 quota_female:
   limit: 150
   members:
     Gender: 'F'
   action: 1
   active: 1
   messageTexts:
     en: 'Thank you — we have reached our quota for this group.'
     de: 'Vielen Dank — wir haben unser Kontingent für diese Gruppe erreicht.'
   urls:
     en: 'https://example.com/closed'
     de: 'https://example.com/geschlossen'
```

---

## Discover: Helper Functions

LimeSeed includes helper functions to explore available **survey settings**, **question types**, **question options**, as well as their valid/default values directly from R. These are especially useful while designing surveys, as they allow you to quickly look up how LimeSurvey features map to YAML fields.

### Survey Settings

Get defaults, valid values, and  description for one or multiple survey settings:

```r
lsh_settings()         # show "all" settings per default
lsh_settings("refurl") # show specific setting if name matches
lsh_settings("mail")   # show all settings matching name or description text
```

### Question types

Get compact or detailed information about one or multiple question types:

```r
lsh_types()                        # show "all" question types per default
lsh_types("F")                     # check for specific question type by known code
lsh_types("text")                  # search for all types matching label or description text
lsh_types(c("array", "numerical")) # search for multiple types at once

lsh_types("F", detailed = TRUE)    # show all available information for choosen question types
```

### Question options

Explore all options or search for specific ones across all or selected question types:

```r
lsh_options()                           # Browse all options
lsh_options("F")                        # options for array type
lsh_options(c("F", "N"))                # union of options for multiple types

lsh_options(search = "validation")      # Search by keyword

lsh_options("F", search = "validation") # Combine type + search

lsh_types("array") |> lsh_options()     # Pipe directly from type discovery
```

## Create: Template Functions

LimeSeed includes template functions to scaffold **settings**, **questions**,
**quota**, and a full **seed** directly from R.

All four functions support the same three usage modes:

```r
lst_settings()                    # print template in the console
x <- lst_settings()               # assign template as list object
lst_settings(path = "templates/") # write YAML file(s)
lst_settings(add_valid = TRUE)    # add inline comments with valid values/types
```

When `path` points to a folder, the helper writes the default file name for that
component. For `lst_seed()`, a folder writes split files
(`settings.yml`, `structure.yml`, `quota.yml`), while a file path writes one
combined YAML seed.

The `example` argument moves from minimal to simple to full, `lang` can be one language
or multilingual, and `add_valid = TRUE` annotates the printed or written YAML.

### Settings

Use `lst_settings()` to scaffold only the survey settings block. 

```r
lst_settings()                               # minimal settings starter
lst_settings("simple", lang = c("en", "de")) # a few common extras, multilingual
lst_settings("full", add_valid = TRUE)       # full template, valid values as comment
```

### Questions

Use `lst_questions()` to scaffold question blocks without groups.

```r
lst_questions()                              # all available types
lst_questions("radio", example = "simple")   # a few common extras
lst_questions(c("radio", "array"))           # selected types
lst_questions("long text", example = "full") # richer example
lst_questions("radio", lang = c("en", "de")) # multilingual texts
```

### Quota

Use `lst_quota()` when you only need the optional quota block.

```r
lst_quota()                     # simple quota example
lst_quota(lang = c("en", "de")) # multilingual quota texts
```

### Full Seed

Use `lst_seed()` to create a complete starter seed with settings, grouped
questions, and optionally quota. The `example` argument `"full"` also adds 
`groupOptions` to the sample group.

```r
lst_seed()

lst_seed(
  example = "simple",
  question_types = c("radio", "long text")
)

lst_seed(
  example = "full",
  question_types = c("radio", "array", "long text"),
  quota = TRUE,
  lang = c("en", "de"),
  add_valid = TRUE
)
```

---

## Report: Codebook

LimeSeed can also create a Quarto-based codebook for review, documentation, or sharing with collaborators.

There are three ways of creating a codebook:
```r
# 1. As part of the whole transformation process
seed_to_tsv("my_survey.yaml", "output/my_survey.tsv", codebook = "output/my_survey_codebook.html")

# 2. Seed directly to an HTML codebook
seed_to_codebook("my_survey.yaml", "output/my_survey_codebook.html")

# 3. More control: build once, then render selected languages
df <- load_seed("my_survey.yaml") |> build_lsdf()

ls_codebook(
  df,
  output_file = "output/my_survey_codebook.html",
  lang = c("en", "de"),
  fields = c("mandatory", "hidden"),
  html_mode = "render"
)

```

## Deploy: Direct Import via the RemoteControl 2 API

Instead of uploading the TSV by hand, LimeSeed can deploy the survey directly
to your LimeSurvey installation through the RemoteControl 2 API. The survey ID
lives in the seed as `settings$sid`. Leave it `NULL` on the first run; LimeSurvey
assigns an ID and LimeSeed writes it back. The same ID is then reused on every
revision:

```r
Sys.setenv(
  LIMESURVEY_URL = "https://limesurvey.example.org",
  LIMESURVEY_USER = "deploy",
  LIMESURVEY_PASSWORD = "..."
)

seed_to_ls("survey.yaml")                   # test deployment; confirmation on replacement
seed_to_ls("survey.yaml", test = FALSE, confirm_sid = 123456)

# same options as seed_to_tsv()
seed_to_ls("survey.yaml", codebook = "codebook.html", open_ls = TRUE)
seed_to_ls("survey.yaml", tsv_file = "output/survey.tsv")

# transport only: deploy any LimeSurvey TSV, e.g. from another source
tsv_to_ls("output/survey.tsv", sid = 123456)

lsr_list_surveys()                            # sid, title, active, answer_count
lsr_write_sid("survey.yaml", sid = 123456)
lsr_open_ls(123456)
```

Every deploy returns a small summary object (`action`, `sid`,
`previous_sid`, `title`, `url`, ...) so you never have to compare IDs by hand.

### Activate, invite, and collect

Activation is explicit: deploy first, review the result, then activate the
survey. For invitation-only surveys, activate the participant table before
adding participants and sending invitations. The same helpers accept a numeric
survey ID or the deployment result.

```r
deployment <- seed_to_ls("survey.yaml", test = FALSE, confirm_sid = 123456)
lsr_activate_survey(deployment)
lsr_activate_tokens(deployment, attributes = "sample_group")

added <- lsr_add_participants(
  deployment,
  data.frame(
    firstname = c("Ada", "Grace"),
    lastname = c("Lovelace", "Hopper"),
    email = c("ada@example.org", "grace@example.org"),
    sample_group = c("treatment", "control")
  )
)
lsr_invite_participants(deployment, tid = added$tid)

lsr_survey_summary(deployment)
lsr_participants(deployment, unused = TRUE, attributes = "sample_group")
responses <- lsr_export_responses(deployment, completion = "complete")
```

Participants/tokens are invitee records; responses are submitted answer data.
`lsr_export_responses()` returns CSV exports as a data frame by default, or
writes the decoded export to `file` when a file path is supplied. The
RemoteControl API must be enabled under LimeSurvey's global **Interfaces**
settings, and the API account must have the required survey permissions.

### Deploy policy

- **Test mode (`test = TRUE`) is the default.** If the stored SID exists,
  LimeSeed reports the existing survey and asks for the exact SID before
  deleting and recreating it.
- **Production mode (`test = FALSE`) uses the same confirmation.** Use
  `confirm_sid = <sid>` for a non-interactive exact-SID confirmation.
- To create a new survey instead of replacing the current one, set
  `settings$sid: null` in the YAML before deployment. The newly assigned SID
  is then written back when `write_sid = TRUE`.
- If LimeSurvey assigns a different SID after an import attempt, the requested
  SID may belong to a survey that is not visible to the configured API user.
  LimeSeed stops, attempts to remove the unintended newly created survey, and
  tells you to choose another SID or set `settings$sid: null`.

### A note on survey URLs

Replacement deletes and recreates the survey. Stored responses, tokens, and
other survey state must be treated as lost. The confirmation report is shown
before deletion; canceling leaves the existing survey unchanged.

`tsv_file` retains the exact TSV used for deployment. Without it, LimeSeed uses
a temporary TSV and removes it after the deployment finishes.

---

### Import an existing LimeSurvey TSV export

Use `tsv_to_seed()` to convert a LimeSurvey survey-structure export back into
the LimeSeed format. Without a `seed` output argument, the function returns a
nested R list that can be inspected or modified:

```r
seed <- tsv_to_seed("limesurvey_survey_123456.tsv")
seed$settings$anonymized <- "Y"
```

For single-language surveys, translated fields such as `titles`,
`questionTexts`, subquestions, and answer options are written as plain scalar
values. Named language mappings are used only when the TSV is multilingual.

Provide `seed` to write YAML instead. A YAML filename creates one combined
file, a folder creates separate component files, and a named character vector
selects explicit component filenames:

```r
# One YAML file containing settings, structure, and optional quota
tsv_to_seed("limesurvey_survey_123456.tsv", "survey.yml")

# Folder containing settings.yml, structure.yml, and optional quota.yml
tsv_to_seed("limesurvey_survey_123456.tsv", "survey-yaml")

# Explicit component paths (one to three entries)
tsv_to_seed(
  "limesurvey_survey_123456.tsv",
  c(
    settings = "yaml/settings.yml",
    structure = "yaml/structure.yml",
    quota = "yaml/quota.yml"
  )
)
```

Written files are reported with absolute paths. Group keys use the TSV's
primary-language group names; empty or repeated names receive unique keys with a
warning. See the array conventions below for special question types.

### Dual-scale and two-axis arrays

For `array dual scale` (type `1`), append `_0` or `_1` to answer keys:

```yaml
dual:
  type: array dual scale
  questionTexts: Rate this item on both scales
  subquestions:
    SQ1: Item
  answerOptions:
    A1_0: First scale
    A1_1: Second scale
```

For `array text` (`;`) and `array numbers` (`:`), use one `subquestions`
mapping with `_y` for rows and `_x` for columns:

```yaml
matrix:
  type: array text
  questionTexts: Enter values
  subquestions:
    SQ1_y: Row
    SQ1_x: Column
```

`seed_to_tsv()` strips these suffixes and writes the LimeSurvey `type/scale`
column: `0` for `_0` and `_y`, `1` for `_1` and `_x`. `tsv_to_seed()` restores
the suffixes without adding `type.scale` fields. Other subquestion metadata and
multilingual texts can still be specified. Legacy text/numeric arrays with X
axis entries in `answerOptions` remain supported. Validate and review imported
surveys: other TSV features may still be lost.

## Inspect filter dependencies

Use `inspect_filters()` to check whether relevance expressions reference
existing, earlier questions and to inspect filters inherited by complete
groups. It accepts a structure/full YAML file, a loaded list, or the data frame
returned by `build_lsdf()`:

```r
filters <- inspect_filters("structure.yml")

filters$valid          # TRUE when every dependency is valid
filters$nodes          # ordered questions and inherited filter state
filters$dependencies   # one row per source -> filtered element
filters$group_members  # questions included by group-level filters
```

Writing a Markdown report stores the summary and all report tables:

```r
filters <- inspect_filters("structure.yml", file = "filter-report.md")
```

For an interactive overview, use `visualize_filters()`. Groups are ordered from
left to right, and every top-level question is placed from top to bottom inside
its group column. A group filter points once to the highlighted group header
instead of drawing an arrow to every included question. By default,
subquestions are shown only when they have their own filter or participate in a
dependency; use `include_unfiltered = TRUE` to include the remaining
subquestions.

```r
# Complete filter network with interactive variable/group selectors
visualize_filters("structure.yml")

# Only the upstream and downstream chain around one variable
visualize_filters("structure.yml", focus = "employment")

# Add subquestions that do not participate in a filter
visualize_filters(
  "structure.yml",
  include_unfiltered = TRUE,
  file = "filter-flow.html"
)
```

The HTML is always a standalone file: JavaScript, CSS, and image resources are
embedded directly, and Pandoc is not required.

Use `direction = "upstream"` or `"downstream"` together with `focus` to limit
the chain further. Direct filters, group filters, unresolved references, and
structural parent-child links use different colors and explanatory tooltips.
See [FILTERS.md](FILTERS.md) for the complete inspection and visualization
reference, including input formats, report tables, identifiers, and tuning
examples.