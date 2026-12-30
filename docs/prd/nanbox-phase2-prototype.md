# Phase 2: NaN-boxed Numeric Fast Lane (Prototype)

## Goal

Reduce VM hot-path overhead by keeping numeric register state in a compact
bit-level representation, so arithmetic and comparison opcodes can avoid
repeated `Value.t -> number` conversions.

## Prototype Scope

This prototype keeps the existing `Value.t` register array as source of truth,
and adds a secondary numeric lane in VM frames:

- `register_num_values : int64 array`
- `register_num_valid : bool array`

The numeric lane stores IEEE-754 double bits using `Int64.bits_of_float` and
decodes with `Int64.float_of_bits`.

## Why This Is "NaN-box Phase 2"

This is the bridge step before full `Value.t` NaN-boxing:

1. Normalized all numeric fast-path writes through dedicated VM helpers.
2. Moved numeric cache storage to raw 64-bit bits.
3. Kept semantics stable by preserving boxed `Value.t` storage.

It validates the dataflow and helper boundaries needed for a full `int64#`
register representation in a future phase.

## Current Encoding

- Integers are encoded as `bits_of_float (float_of_int n)`.
- Floats are encoded as `bits_of_float f`.
- Reads use `float_of_bits`.

Note: this prototype does not yet add custom NaN payload tagging for non-float
immediates. That is planned in the full lane replacement.

## Full NaN-box Follow-up

Next step is replacing `registers : Value.t array` hot numeric traffic with a
primary `int64#` lane in VM operations, while materializing boxed `Value.t`
only when required by non-numeric operations.
