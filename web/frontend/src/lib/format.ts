const intFmt = new Intl.NumberFormat('en-US');

export const fmtInt = (n: number) => intFmt.format(Math.round(n));

export const fmtPct = (p: number | null | undefined, digits = 1) =>
	p == null || !isFinite(p) ? '—' : `${(p * 100).toFixed(digits)}%`;

/** "Andy BARR" -> "Andy Barr", "jefferson" -> "Jefferson" (like stringr::str_to_title). */
export function titleCase(s: string): string {
	return s.toLowerCase().replace(/(^|[\s\-'"(/.])(\p{L})/gu, (_, sep, ch) => sep + ch.toUpperCase());
}

export function escapeHtml(s: string): string {
	return s.replace(/[&<>"']/g, (c) => `&#${c.charCodeAt(0)};`);
}

/** Fallback swatch for candidates whose code has no ramp (e.g. IND5+, IND10). */
export const NEUTRAL = '#9ca3af';
