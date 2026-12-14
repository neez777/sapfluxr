# Probe reinstallations and wound growth

A wound around the probe needles widens while the probe is in the tree. When
the probe is moved to a fresh hole, the wound starts again. `correct_wound()`
follows this with a wound diameter for every reading, and uses it to choose the
wound correction coefficients (`?correct_wound`,
`vignette("zero-flow-and-corrections")`).

## Where the wound diameter comes from

In order of precedence:

1. `correct_wound(x, wound_diameter = 0.26)`: one fixed diameter in cm.
2. The wood properties' `wound_correction` settings, described below.
3. The wood properties' `wound_diameter_cm`, a fixed diameter.

## Wood properties settings

```yaml
wound_correction:
  drill_bit_diameter_mm: 2.0     # the hole
  wound_addition_mm: 0.3         # dead wood on each side of the hole
  initial_date: 2024-01-10 09:00 # first installation
  final_date: 2024-12-15 14:00   # when the last wound was measured
  final_diameter_mm: 3.4         # the last wound, measured at removal
  reinstall_dates:               # each move to a fresh hole
    - 2024-04-02 10:30
    - 2024-08-20 11:00
  reinstall_measured_diameters:  # wound measured at each removal (mm), or null
    - 3.1
    - null
```

Every installation starts at the drill bit plus the addition on each side
(here 2.0 + 2 x 0.3 = 2.6 mm) and grows in a straight line:

- The last installation grows from its start to `final_diameter_mm` at
  `final_date`, and stays there after it.
- An earlier installation with a measured diameter grows to that diameter at
  its reinstallation date.
- An earlier installation without one (`null`, `NA`, or fewer diameters than
  dates) grows at the last installation's rate.

Without `initial_date`, the first reading counts as the first installation.
Without `final_date` and `final_diameter_mm`, the last installation does not
grow, and nor do earlier ones without a measured diameter. With no dates at
all, the wound stays at its starting size.

Times are read in the site's standard time.

## Setting reinstallations when correcting

`correct_wound()` can replace the wood file's reinstallations, which is handy
when trying them out:

```r
x <- correct_wound(x,
                   reinstall_dates = c("2024-04-02 10:30", "2024-08-20 11:00"),
                   reinstall_diameters = c(3.1, NA))
plot_data(x, "wound")   # the wound diameter at every reading
```

`reinstall_dates = character(0)` removes them. Both arguments are recorded in
the analysis history, so `write_script()` repeats them. They need the
time-varying wound (`drill_bit_diameter_mm`) and cannot be combined with a fixed
`wound_diameter`.

## One measured diameter per installation

If each installation's wound was measured but its growth is not of interest,
give one diameter per installation instead:

```yaml
wound_correction:
  drill_bit_diameter_mm: 2.0
  reinstall_dates:
    - 2024-04-02 10:30
    - 2024-08-20 11:00
  wound_at_reinstall_mm: [2.6, 2.3, 2.8]   # one more than the dates
```

Each installation then keeps its diameter throughout. When
`wound_at_reinstall_mm` is set it takes precedence: the growth settings and
`reinstall_measured_diameters` are not used.

## Checks

- Reinstallation dates must be in time order.
- `wound_at_reinstall_mm` must have one more value than `reinstall_dates`.
- `reinstall_diameters` in `correct_wound()` needs one value (or `NA`) per
  date, and the values must be positive.
- A diameter outside the coefficient table's range is held at the table's
  end, with a warning.
