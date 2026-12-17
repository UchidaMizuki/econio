# io_trophic_level validates paths

    Code
      io_trophic_level(iotable, paths = "indirect")
    Condition
      Error in `io_trophic_level()`:
      ! `paths` must be one of "direct" or "all", not "indirect".
      i Did you mean "direct"?

# io_trophic_level validates path_ends

    Code
      io_trophic_level(iotable, path_ends = "start")
    Condition
      Error in `io_trophic_level()`:
      ! `path_ends` must be one of "none", "input", "output", or "both", not "start".

