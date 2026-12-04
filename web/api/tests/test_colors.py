import pytest

from app.colors import NO_COLOR, fill_color

# Reference values from R: grDevices::colorRamp(ramp, space = "Lab") at
# t = clamp((share - 0.5) / 0.35), i.e. pol_pal_xl() in R/mod_elections.R.
R_REFERENCE = [
    ("REP", 0.4, "#fff4f0"),
    ("REP", 0.55, "#fedfd2"),
    ("REP", 0.6, "#fcbaa0"),
    ("REP", 0.7, "#fa6a4a"),
    ("REP", 0.8, "#cb181d"),
    ("REP", 0.95, "#99000c"),
    ("DEM", 0.4, "#f7faff"),
    ("DEM", 0.55, "#deebf7"),
    ("DEM", 0.6, "#c5daee"),
    ("DEM", 0.7, "#6badd6"),
    ("DEM", 0.8, "#2071b4"),
    ("DEM", 0.95, "#074593"),
    ("IND1", 0.4, "#fcfafd"),
    ("IND1", 0.55, "#dedeed"),
    ("IND1", 0.6, "#c4c5e0"),
    ("IND1", 0.7, "#918dc2"),
    ("IND1", 0.8, "#674ba0"),
    ("IND1", 0.95, "#53268e"),
]


def rgb(h: str) -> tuple[int, ...]:
    return tuple(int(h[i:i + 2], 16) for i in (1, 3, 5))


@pytest.mark.parametrize("code,share,expected", R_REFERENCE)
def test_matches_r_colorramp(code, share, expected):
    got = fill_color(code, share)
    # R's rgb() rounds slightly differently; allow +-2 per channel
    assert all(abs(a - b) <= 2 for a, b in zip(rgb(got), rgb(expected))), (got, expected)


@pytest.mark.parametrize("code", [None, "IND5", "Tie", "LIB"])
def test_uncolored_codes(code):
    assert fill_color(code, 0.9) == NO_COLOR
