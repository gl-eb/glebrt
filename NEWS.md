# glebrt (development version)

- Set minimum version number of ggplot2 to 4.0.0
  - Allow setting default ink, paper and accent as well as continuous and discrete colour palettes
- Add `unites()`, a shortcut to calling `tidyr::unite()` multiple times on different (and potentially overlapping) sets of columns

# glebrt 0.8.0

- Refactor `set_ggplot_theme()`
  - Use `systemfonts` instead of `sysfonts` and `showtext`
  - Only take a font family name as argument. Non-standard weights have to be declared using `systemfonts::register_variant()`
- Improve testing

# glebrt 0.7.0

- Add `breaks_integer()`
- Renamed `some()` to `some_of()` to resolve conflict with `purrr::some()`
- Fix how `spell_range()` deals with the spelling threshold (the number 10)

# glebrt 0.6.0

- Add tests for logical vectors: `some()` and `same()`
- Spell out numeric vectors using `spell_numbers()` and ranges using `spell_range()`
- Deselect columns filled entirely with `NA` using `deselect_na()`
- Get axis breaks with a specified interval using `breaks_interval()`
- Restore legend customisation of a ggplot2 object to defaults using `unset_legend()`
- Check function arguments and set up testing
- Use `stringi::stri_join()` instead of `paste()` and `paste0()`
- Improve function documentation

# glebrt 0.5.0

- Refactor `breaks_limits()`
- Ensure `ggplot2::geom_text()` and `ggplot2::geom_label()` use font set by `set_ggplot_theme()`

# glebrt 0.4.0

- Simplify `breaks_limits()` and allow more control over replacement of computed breaks

# glebrt 0.3.0

- Add `get_greys()` which returns up to five different shades of grey
- Add functions for setting classes
  - `set_class()`: A pipeable version of `class(x) <-`
  - `deframe_with_class()`: First calls `tibble::deframe()` on a data.frame, then calls `set_class()` on each element of the resulting vector
- Add `enumerate()` which returns the number of unique values found in a column of a data.frame
- Add `paste_conjunction()` which collapses a vector with commas as well as a conjunction

# glebrt 0.2.1

- Fix `get_precision()` behaviour if input contains integers
- Fix `breaks_limits()` behaviour when maximum value is larger than the highest break value
- Fix `breaks_limits()` example

# glebrt 0.2.0

- Add `breaks_limits()` for axes where explicitely labelling the limits is useful
- Add `get_precision()` to get the precision (i.e. number of significant digits) of the elements of a numeric vector
- Add precision rounding
  - `ceiling_precision()`: Round up to the closest number of a specified precision
  - `floor_precision()`: Round down to the closest number of a specified precision

# glebrt 0.1.0

- Initial release
- Add `set_ggplot_theme()`
