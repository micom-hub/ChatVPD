Consider the following example extraction configuration for hospital notes

These config files are basically descriptive, machine-readable metadata that is then plugged into an engine to make an executable ellmer schema
```{r}
hospital_notes_config <- function() {
  list(
    name = "hospital_notes",

    inputs = c(
      "comments",
      "hospitalized",
      "pneumonia",
      "thrombocytopenia",
      "other_complications",
      "other_complication_details"
    ),

    instructions = "...",

    output = list(
      value_type = "text",
      evidence_required = TRUE
    ),

    prepare = identity,

    validate = chatvpd_validate_text_output
  )
}
```

## Fields explained:


- name: This is the extraction name used in the caller
ex: `extractions = c("hospital_notes", ...)`


- inputs: these are the standardized input names that this config looks at, which are mapped in the user call
ex: `inputs = list(comments = {source comment col}, hospitalized = {source hospitalized col})

- instructions: The prompt provided to the model. Should include stuff like what to extract, what to exclude, how to handle uncertainty, which inferences are prohibited, when to return nothing, and evidence requirements

- output: description of intended output structure
output = list(value_type = "text", evidence_required = TRUE)

- prepare: pre-processing for the input. These could include things like parsing a structure, adding context, etc. 
(identity returns it unchanged)

- validate: A function called to deterministically check candidate output





