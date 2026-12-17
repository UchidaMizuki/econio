# io_network() aborts on negative transactions

    Code
      io_network(iotable_negative)
    Condition
      Error:
      ! Can't build the industry network from negative domestic intermediate transactions.
      x Found 1 negative transaction.

# io_network() aborts on negative totals at restricted path ends

    Code
      io_network(iotable, path_ends = "output")
    Condition
      Error:
      ! Can't weight paths by the shares of "final_demand" and "export" in total output.
      x Found 1 industry with a negative total of "final_demand" and "export".
      i Adjust the table beforehand, or use another `path_ends`.

---

    Code
      io_network(iotable, path_ends = "input")
    Condition
      Error:
      ! Can't weight paths by the shares of "value_added" and "import" in total input.
      x Found 1 industry with a negative total of "value_added" and "import".
      i Adjust the table beforehand, or use another `path_ends`.

# io_network(paths = "all") aborts when the sums over paths diverge

    Code
      io_network(iotable, paths = "all")
    Condition
      Error:
      ! The sums of transactions over all paths do not converge.
      x The spectral radius of the domestic input coefficient matrix is 2, not less than 1.
      i It is less than 1 when every industry has positive value added plus imports.

