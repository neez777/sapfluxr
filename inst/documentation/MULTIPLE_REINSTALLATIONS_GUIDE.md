# Probe reinstallations and wound growth

A wound around the probe needles widens while the probe is in the tree. When
the probe is moved to a fresh hole, the wound starts again. `correct_wound()`
follows this with a wound width for every reading, and uses it to choose the
wound correction coefficients (`?correct_wound`,
`vignette("zero-flow-and-corrections")`).

## Where the wound width comes from

In order of precedence:

1. `correct_wound(x, wound_diameter = 0.26)`: one fixed width in cm.
2. `wound_diameter_mm` in the tree file: measured widths, used as they are.
3. The rest of the tree file's `installation` section, described next.

## In the tree file

```yaml
installation:
  drill_bit_diameter_mm: 2.0       # the hole
  wound_addition_mm: 0.3           # dead wood on each side of the hole
  installed: 2024-01-10 09:00      # first installation
  removed: 2024-12-15 14:00        # when the last wound was measured
  final_wound_diameter_mm: 3.4     # the last wound, measured at removal
  reinstalled: [2024-04-02 10:30, 2024-08-20 11:00]   # each move to a fresh hole
  wound_when_removed_mm: [3.1, ~]  # wound measured at each move, ~ if not measured
```

Every installation starts at the drill bit's width plus the addition on each
side (here 2.0 + 2 x 0.3 = 2.6 mm) and grows in a straight line:

- The last installation grows from its start to `final_wound_diameter_mm` at
  `removed`, and stays there after it.
- An earlier installation with a measured width grows to that width at its
  reinstallation date.
- An earlier installation without one (`~`, or fewer widths than dates) grows
  at the last installation's rate.

Without `installed`, the first reading counts as the first installation.
Without `removed` and `final_wound_diameter_mm`, the last installation does not
grow, and nor do earlier ones without a measured width. With no dates at all,
the wound stays at its starting size.

Times are read in the site's standard time.

## Setting reinstallations when correcting

`correct_wound()` can replace the tree file's reinstallations, which is handy
when trying them out:

```r
x <- correct_wound(x,
                   reinstall_dates = c("2024-04-02 10:30", "2024-08-20 11:00"),
                   reinstall_diameters = c(3.1, NA))
plot_data(x, "wound")   # the wound width at every reading
```

`reinstall_dates = character(0)` removes them. Both arguments are recorded in
the analysis history, so `write_script()` repeats them. They need
`drill_bit_diameter_mm` in the tree file and cannot be combined with a fixed
`wound_diameter`.

## One measured width per installation

If each installation's wound was measured but its growth is not of interest,
give one width per installation instead:

```yaml
installation:
  reinstalled: [2024-04-02 10:30, 2024-08-20 11:00]
  wound_diameter_mm: [2.6, 2.3, 2.8]   # one more than the dates
```

Each installation then keeps its width throughout, and the growth settings are
not used.

## Checks

- Reinstallation dates must be in time order.
- `wound_diameter_mm` must have one more value than `reinstalled`.
- `reinstall_diameters` in `correct_wound()` needs one value (or `NA`) per
  date.
