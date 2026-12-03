# io_induced_production checks its inputs

    Code
      io_induced_production(1)
    Condition
      Error in `io_induced_production()`:
      ! `data` must be an <econ_io_table> object, not a number.

# io_self_sufficiency_rate is only defined for competitive import tables

    Code
      io_self_sufficiency_rate(read_iotable_dummy(name))
    Condition
      Error in `io_self_sufficiency_rate()`:
      ! `io_self_sufficiency_rate()` is not implemented for <econ_io_table_noncompetitive_import/econ_io_table_regional/econ_io_table/ddf_col>.

---

    Code
      io_self_sufficiency_rate(read_iotable_dummy(name))
    Condition
      Error in `io_self_sufficiency_rate()`:
      ! `io_self_sufficiency_rate()` is not implemented for <econ_io_table_noncompetitive_import/econ_io_table_multiregional/econ_io_table/ddf_col>.

