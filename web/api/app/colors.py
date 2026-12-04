"""Map fill colors -- a port of pol_pal_xl() from R/mod_elections.R.

Hue encodes the winning party (or, in primaries / nonpartisan races, the
candidate's slot IND1-IND4); darkness encodes the winning share. The
competitive range 50% -> 85% spans the whole ramp and bigger wins saturate.
Ramps are interpolated in CIELAB like grDevices::colorRamp(space = "Lab").
"""

RAMPS: dict[str, list[str]] = {
    "REP": ["#fff5f0", "#fee0d2", "#fcbba1", "#fc9272", "#fb6a4a", "#ef3b2c", "#cb181d", "#99000d"],
    "DEM": ["#f7fbff", "#deebf7", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594"],
    "IND1": ["#fcfbfd", "#dadaeb", "#bcbddc", "#9e9ac8", "#807dba", "#6a51a3", "#54278f"],
    "IND2": ["#fff5eb", "#fdd0a2", "#fdae6b", "#fd8d3c", "#f16913", "#d94801", "#8c2d04"],
    "IND3": ["#f7fcf5", "#c7e9c0", "#a1d99b", "#74c476", "#41ab5d", "#238b45", "#005a32"],
    "IND4": ["#f7f4f9", "#d4b9da", "#c994c7", "#df65b0", "#e7298a", "#ce1256", "#91003f"],
}
NO_COLOR = "#f0f0f0"
SCALE_LO, SCALE_HI = 0.5, 0.85

# D65 reference white
_XN, _YN, _ZN = 0.95047, 1.0, 1.08883


def _srgb_to_linear(c: float) -> float:
    return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4


def _linear_to_srgb(c: float) -> float:
    c = min(max(c, 0.0), 1.0)
    return 12.92 * c if c <= 0.0031308 else 1.055 * c ** (1 / 2.4) - 0.055


def _f(t: float) -> float:
    return t ** (1 / 3) if t > (6 / 29) ** 3 else t / (3 * (6 / 29) ** 2) + 4 / 29


def _finv(t: float) -> float:
    return t ** 3 if t > 6 / 29 else 3 * (6 / 29) ** 2 * (t - 4 / 29)


def hex_to_lab(h: str) -> tuple[float, float, float]:
    r, g, b = (_srgb_to_linear(int(h[i:i + 2], 16) / 255) for i in (1, 3, 5))
    x = 0.4124564 * r + 0.3575761 * g + 0.1804375 * b
    y = 0.2126729 * r + 0.7151522 * g + 0.0721750 * b
    z = 0.0193339 * r + 0.1191920 * g + 0.9503041 * b
    fx, fy, fz = _f(x / _XN), _f(y / _YN), _f(z / _ZN)
    return 116 * fy - 16, 500 * (fx - fy), 200 * (fy - fz)


def lab_to_hex(lab: tuple[float, float, float]) -> str:
    L, a, b = lab
    fy = (L + 16) / 116
    x, y, z = _XN * _finv(fy + a / 500), _YN * _finv(fy), _ZN * _finv(fy - b / 200)
    r = 3.2404542 * x - 1.5371385 * y - 0.4985314 * z
    g = -0.9692660 * x + 1.8760108 * y + 0.0415560 * z
    bl = 0.0556434 * x - 0.2040259 * y + 1.0572252 * z
    return "#" + "".join(f"{round(_linear_to_srgb(c) * 255):02x}" for c in (r, g, bl))


_LAB_RAMPS = {k: [hex_to_lab(c) for c in v] for k, v in RAMPS.items()}


def ramp(code: str, t: float) -> str:
    """Color at position t (0..1) along a party's ramp."""
    stops = _LAB_RAMPS[code]
    t = min(max(t, 0.0), 1.0) * (len(stops) - 1)
    i = min(int(t), len(stops) - 2)
    frac = t - i
    a, b = stops[i], stops[i + 1]
    return lab_to_hex(tuple(a[k] + (b[k] - a[k]) * frac for k in range(3)))


def fill_color(code: str | None, share: float | None) -> str:
    """Fill for a unit won by `code` with `share` of the vote (pol_pal_xl)."""
    if code not in RAMPS:
        return NO_COLOR
    t = 0.0 if share is None else (share - SCALE_LO) / (SCALE_HI - SCALE_LO)
    return ramp(code, t)
