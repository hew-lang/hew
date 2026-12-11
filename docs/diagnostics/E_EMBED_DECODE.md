# E_EMBED_DECODE

The file given to `embed!` does not match the expected type.

`embed!` decodes the file into the expected type while compiling. The error
points into the data file and says what did not fit: a syntax error, a missing
or unknown field, a value of the wrong type, or a duplicate map key.

## How to fix

Fix the data file, or change the type so that it describes the data. Field keys
follow the same rules as the run-time decoders, including `#[serial(key =
"...")]` and `#[serial(case = "...")]`.
