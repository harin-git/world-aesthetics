# Experiment files

The three studies were run with [PsyNet](https://psynet.dev) 11.8.0. These are the experiment definitions as deployed, kept so the procedure can be checked and replicated. They are not complete PsyNet projects, so they won't run on their own. A replication needs a PsyNet 11.8.0 project scaffold (`config.txt`, requirements and the small local helper modules the scripts import, such as `utils.py`) plus the instruction media.

| File | Study |
|---|---|
| `online/online_experiment.py` | Online survey in 61 countries, one modality per participant |
| `lab/lab_experiment.py` | Home and laboratory validation in Frankfurt, German, all five modalities |
| `tsimane/tsimane_experiment.py` | Field study with the Tsimane', all five modalities with spoken instructions and thumb-image response keys |
| `tsimane/colour_blindtest.py` | Simplified Ishihara check used in the field study |
| `custom_graphics.py` | Graphics primitives (frame, rectangle, path) used to draw the visual stimuli, shared by all three studies |
| `translations/template.csv` | English master of every participant-facing string, keyed by name |
| `translations/validated/<locale>.csv` | Validated translation for each language |

The online and laboratory scripts load their text with `load_experiment_text()` from `translations/validated/<locale>.csv`, using the keys in `template.csv` (for example `main_question`). The Tsimane' study gave its instructions as spoken recordings in Tsimane', which are not included.

Main-task stimuli are not stored files. On each trial the experiment draws two parameters from uniform distributions and renders the image or synthesises the sound in the browser, following the parameters in the paper's Methods (Stimuli and procedure).
