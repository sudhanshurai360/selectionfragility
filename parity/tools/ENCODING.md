# Language-neutral argument encoding (format 2)

The recorders (`record_calls.R`, `record_plugin.py`) write call arguments in this JSON encoding;
the decoders (`sf_dec` in `sf_cases.R`, `dec` in `sf_cases.py`) read it. Both sides implement
exactly these rules. Every token is a one-key JSON object whose key starts with `$`. An unknown
token is an error in both decoders.

## Scalars

- Plain JSON numbers, strings and booleans are scalars. An R vector of length 1 is written as a
  scalar (R has no separate scalar type).
- Special numbers are strings: `"NaN"`, `"Inf"`, `"-Inf"`.
- A missing value is `{"$na": true}`: R `NA`, or Python `None` anywhere other than as a whole argument (inside a sequence or as a dict value).
- A null argument is `{"$null": true}`: R `NULL`, Python `None` as a whole argument.

## Vectors and collections

| Token | Meaning |
|---|---|
| `{"$vec": {"type": T, "values": [...]}}` | An R atomic vector of length other than 1, or a Python list/tuple/1-D array of scalars. `T` is `"double"`, `"integer"`, `"logical"` or `"character"`, so empty and all-NA vectors keep their type. Elements are scalars, `{"$na": true}` or special-number strings. |
| `{"$list": [[name, value], ...]}` | A named collection (R named list, Python dict) as ordered pairs, keeping order and empty (`""`) names. Duplicate or missing names are refused as language-only (below). |
| `{"$named": {"type": T, "names": [...], "values": [...]}}` | An R named atomic vector. |
| `{"$ulist": [...]}` | An unnamed list of encoded values. |

## Dates and times

| Token | Meaning |
|---|---|
| `{"$dates": [...]}` | Calendar dates as `"YYYY-MM-DD"` strings, or `{"$na": true}`. |
| `{"$datetimes": {"values": [...], "tz": Z}}` | Times as `"YYYY-MM-DDTHH:MM:SS"` in zone `Z`. `Z` is an IANA name, or `null` for a naive Python timestamp. |

## Tables and panels

| Token | Meaning |
|---|---|
| `{"$matrix": {"nrow": n, "ncol": k, "columns": [[...], ...], "colnames": [...] or null}}` | An R numeric matrix, or a Python 2-D array. A Python array has no column names. A matrix with column names decodes to a pandas DataFrame in Python. |
| `{"$frame": {"columns": [...], "data": [[...], ...], "index": I}}` | A data frame. Columns are in order and may repeat; `data` is aligned with `columns`. `I` is `null` for the default row index (R's automatic 1..n row names, or pandas' default RangeIndex 0..n-1); otherwise it is an encoded vector. |
| `{"$panel": {"losses": {"$list": ...}, "weights": {"$vec": ...}, "labels": <encoded>, "labels_are_positional": bool}}` | A validated panel, rebuilt WITHOUT re-validation, so a deliberately edited panel replays as the test saw it. |

## Files

- `{"$file_content": "..."}` is a path to a temporary file holding this text.
- `{"$tmp_path": true}` is a fresh, non-existent temporary path.

## Language-only inputs

The recorder drops (and counts by reason) a call with an input the other language cannot
represent. Such calls stay in their own language's suite and are not shared:
- R: factors, `I()` (AsIs) lists, non-numeric matrices, lists with duplicate or missing names, and `NA`
  as a whole argument (e.g. `seed = NA`: Python has no counterpart; its `None` means "use the
  default").
- Python: pandas Series, extension dtypes (e.g. `Float64`), DataFrames with duplicate index
  labels, non-string column names or dict keys, mixed-type sequences, timestamps in several time
  zones, arrays with more than two dimensions, and objects with no encoding.

## Fidelity check

Before keeping a call, each recorder replays it in its own language: encode, write JSON, read it
back, decode, call, and compare the outcome with a direct call on the test's original arguments
(status, error text, value and warnings). Calls whose replay differs are dropped and counted by
reason, so every shared case reproduces its source test's outcome in the recording language, under
the same comparison rules as the parity tests (PARITY.md section 6).
