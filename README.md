# ChatVPD

**12/21/2026** ChatVPD is forked from FoodGPT, a project designed to take surveillance outputs from GI outbreak investigations, structure them, and feed them into a local LLM in order to extract insights and return an analysis-ready dataframe, to speed up the analytic process and reduce the data entry burden on analysts.

We will be adapting this to perform a similar function, but for vaccine preventible diseases. This will keep the core ollama communication and extraction structures, but will require some stripping for parts and rebuilding new components.

## Project Plan

#### Features to remove:
1. Source mappings for GI-specific stuff (mdss_food_item, etc.)
2. Food event analyses and reconcilliation
3. All the food extraction specific info
4. All GI-specific outputs (food aliases, food-level review exports, etc.)
5. All the GI-oriented experiments, artifacts, and fixtures (replace with VPD relevant ones)

#### Features to add:

Features to make it work with VPDs:
1. VPD input concept definitions

We will organize inputs around concepts like:
- clinical signs, symptoms, onset
- vaccination history
- lab testing
- exposure settings/encounters
- travel history
- hospitalization and outcomes
- investigation context + narrativee notes (comments)

These concepts will be user-configured, and identify:
- which cols pull from the source column
- structural relationships between fields
- any deterministic transformations to apply to them
- whether we need the LLM to interpret this model feature or not
- Expected output, validation requirements, evidence, etc.


2. Tidyverse-style column structure helpers for working with MDSS

Based on some unique MDSS structuring, we will write a helper script for:
- coded-response mappings
- parallel indexed groups (when MDSS has stuff like \[0],\[1],... within a col that corresponds with other cols)
- Repeated column blocks (multi-col responses)
- Narrative groupings 
- Date fields

These helpers will preserve raw values + structured value

3. Common intermediate structure for stage between parsing and extraction
- separate case id and context, facts, narratives that need interpreting, source references, input validation findings

4. Local engine for extraction from MDSS

5. Deterministic checks on LLM output (QAQC on outputs basically)

6. Candidate outputs versus accepted outputs filter (filter out rows needing further review)

7. YAML config
- after all this works, we will write a yaml configurer that allows the user to use easily configure LLM prompts and their corresponding input cols to work with other VPDs or other input datasets without having to recode the whole thing

8. Wrappers
- Make a tidyverse-like function interface to prepare and inspect MDSS inputs, run the extraction, retrieve line lists or related tables, review findings in different views, export them easily

9. Reproducibility and Evaluation
- Create versions of prompts and validations
- Write a "test" suite of known inputs, expected behavior, and observed outputs.


# The new sauce - making it tidyverse compatible through mutate

We will provide composable R functions to extract specific things from specific parts of surveillance data.

Instead of the old end-to-end processor, we will make them kind of like individual prompts where users combine:
- deterministic source pre-processing 
- a configurable and "on-rails" LLM extraction
- Output assembly and reviews

We will work with a generic chatvpd() function that is the basis for custom extraction protocols. Then on top of this, we will configure chatvpd_extract_*() functions to provide more convenient, validated defaults for recurring tasks. This will also enable us to ship it as a useful product for specific usecases without sacrificing any custom functionality or adaptability.

Eventually we will probably make the engine more generic and make all specificity at the disease wrapper level

## The function call
A generic extraction will look something like:
```{r}
chatvpd(
  input_cols,
  structure,
  prompt,
  model, #Note, somehow make the model a global option chatvpd_setmodel("model name")
  config
)

# Then we will make preconfigured extractions like
chatvpd_extract_hospitalization_notes()
chatvpd_extract_transmission()
chatvpd_extract_travel()
chatvpd_extract_pregnancy_status()

# In this way, not all helpers need an LLM, and some can be donw without chatvpd dependency altogether
```

### Things to figure out!

Vectorization - Because we want it to work within mutate, we need to make it rowwise.

To facilitate this, we need to take a named list of equal length input vectors, then we handle the row-wise features internally

Something like:

```{r}
mdss_df %>%
  dplyr::mutate(
    extraction = chatvpd_extract(
      # cols made available to the llm
      inputs = list(
        comments = Comments_or_Additional_Inform,
        hospitalized = Patient_Hospitalized,
        pneumonia = Pneumonia_,
        transmission_setting = Transmission_Setting__Where_d
      ),
      # preconfigured extraction operations
      extractions = list(
        hospital_notes = "hospitalization_notes_v1",
        transmission = "transmission_v1"
      ),
      model = model,
      config = config
    )
  )
```

chatvpd_extract will operate on each row by
- validating and preparing named inputs
- resolving requested extraction configs
- combining instructions/schemas under output keys
- include the shared source text once
- call chatvpd() 

Each extraction configuration will require:
- ID 
- Task instructions (prompts)
- Output schema (types and permitted vals)
- Validators (deterministic checks to apply)
- What to do if info is absent 


# Feature jotting for things to add down the road
- A component that recommends which model to use based off 
memuse::Sys.meminfo()
