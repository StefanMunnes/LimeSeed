- replace `ls_codebook()` with `render_codebook()` for compiled survey data
  frames and TSV files; use `seed_to_codebook()` for validated seed inputs


# LimeSeed 0.0.9

- import LimeSurvey TSV survey exports with `tsv_to_seed()` as an R seed
  object, one combined YAML file, a folder of component files, or explicitly
  named `settings`, `structure`, and `quota` files
- extend RemoteControl deployment support with helpers to activate surveys and
  participant tables, add/list participants and tokens, send invitations,
  retrieve fieldwork summaries, and export response data
- add more API remote functions to activate survey/participants and get different data (participants, summary, data)

# LimeSeed 0.0.8

- Deploy surveys directly to LimeSurvey (RemoteControl 2 API):

  - Added `seed_to_ls()`, `tsv_to_ls()`, and `lsr_list_surveys()`.
  - Implemented safety confirmations and reporting when replacing existing surveys.
  - Added `lsr_write_sid()` to manually record survey ID in the seed YAML while preserving comments and key order.
- ls_codebook() function now takes also seed as input
- E-Mail fields are now changeable survey settings
- simplify imported single-language text fields to scalar YAML values instead
  of nesting them below a language code
- `seed_to_codebook()` function `fields` takes now exclusive list of used
  elements, not additional to default basics (still used if NULL)
- add validation for max length of question codes
- codebook add page numbers for pdf output
- correct style of help question option output

# LimeSeed 0.0.7

- codebook options: named `fields` labels, `rm_hidden`, and `rm_vars`
- bulk question option changes with `set_question_options()` and
  `seed_to_tsv(..., question_options = list(...))`
- `lsh_options()` now prints options alphabetically, wraps long descriptions,
  and only shows the multilingual footnote when multilingual options are listed
- question option metadata now declares `valid` value types explicitly in
  `survey_defs.R`, so helper output shows values such as `character` and
  `numeric` instead of falling back to `any`

# LimeSeed 0.0.6

- create codebooks in different formats with quarto from seed with `seed_to_codebook()` or on the fly with `seed_to_tsv(..., codebook = "codebook.html")`
- new option for better testing of survey: change default values of survey settings and questions

# LimeSeed 0.0.5

- add template generator functions (lst_) for settings, questions, quota, and seed

# LimeSeed 0.0.4

- add helper functions (lsh_) for survey settings, question types and question options

# LimeSeed 0.0.3

- new naming convention: remove sprout, all seed
- standalone `validate_seed()` function with line by line reporting and df export

# LimeSeed 0.0.2

- new code base: remove dependency from limonaid
- explicit definitions for every question, options, and quota in `survey_defs.R` vor validation and helper functions

# LimeSeed 0.0.1

Initial version !
