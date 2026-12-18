# io_table_transfer_negative_end() aborts on competitive import type tables

    Code
      io_table_transfer_negative_end(iotable)
    Condition
      Error in `io_table_transfer_negative_end()`:
      ! `data` must be a noncompetitive import type input-output table.
      i Convert it with `io_table_to_noncompetitive_import()` first.

# io_table_remove_reexport() warns and removes up to the exports when the excess exceeds them

    Code
      actual <- io_table_remove_reexport(iotable)
    Condition
      Warning:
      Imports exceed regional demand by more than exports, so some import coefficients stay above 1.
      * industry_1: excess 5, exports 2.
      i Only up to the exports are removed as re-exports.

# io_table_remove_reexport() errors for noncompetitive import type tables

    Code
      io_table_remove_reexport(iotable)
    Condition
      Error in `io_table_remove_reexport()`:
      ! `data` must be a competitive import type input-output table.
      i Re-exports can only be identified when imports are recorded by product.

# io_table_remove_reexport() validates exclude_negative

    Code
      io_table_remove_reexport(iotable, exclude_negative = "yes")
    Condition
      Error in `io_table_remove_reexport()`:
      ! `exclude_negative` must be `TRUE` or `FALSE`, not the string "yes".

