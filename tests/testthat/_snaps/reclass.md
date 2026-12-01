# io_reclass() names the values whose weights don't sum to 1

    Code
      io_reclass(iotable, input_sector_data = input_sector_data)
    Condition
      Error in `io_reclass()`:
      ! The weights in `input_sector_data` must sum to 1 for each `from` value.
      x industry_2: 1.1.

# io_reclass() rejects missing weights

    Code
      io_reclass(iotable, input_sector_data = input_sector_data)
    Condition
      Error in `io_reclass()`:
      ! The weights in `input_sector_data` must sum to 1 for each `from` value.
      x industry_2: NA.

# io_reclass() checks for `from` values that aren't in the table

    Code
      io_reclass(iotable, input_sector_data = sector_data, check_axes = FALSE)
    Condition
      Error in `io_reclass()`:
      ! `from` in `input_sector_data` has 1 value that isn't in the table:
      x "industry_9"
      i Use `extra_from = "ignore"` to drop them.

---

    Code
      out <- io_reclass(iotable, input_sector_data = sector_data, check_axes = FALSE,
        extra_from = "warn")
    Condition
      Warning in `io_reclass()`:
      `from` in `input_sector_data` has 1 value that isn't in the table:
      x "industry_9"

# io_reclass() validates its scalar arguments

    Code
      io_reclass(iotable, weight_tolerance = "x")
    Condition
      Error in `io_reclass()`:
      ! `weight_tolerance` must be a number, not the string "x".

---

    Code
      io_reclass(iotable, check_axes = "yes")
    Condition
      Error in `io_reclass()`:
      ! `check_axes` must be `TRUE` or `FALSE`, not the string "yes".

---

    Code
      io_reclass(iotable, from_col = 1)
    Condition
      Error in `io_reclass()`:
      ! `from_col` must be a single string, not the number 1.

# io_reclass_common() validates its arguments

    Code
      io_reclass_common(1, x_col = "x", y_col = "y")
    Condition
      Error in `io_reclass_common()`:
      ! `data` must be a data frame, not a number.

---

    Code
      io_reclass_common(data, x_col = "x", y_col = "x")
    Condition
      Error in `io_reclass_common()`:
      ! `x_col` and `y_col` must be different.

---

    Code
      io_reclass_common(data, x_col = "x", y_col = "y")
    Condition
      Error in `io_reclass_common()`:
      ! `x` in `data` must not have missing values.

# io_reclass_common() rejects duplicate common names

    Code
      io_reclass_common(data, x_col = "x", y_col = "y")
    Condition
      Error in `io_reclass_common()`:
      ! Common values must have unique names.
      x Names used by more than one common value: "b".

