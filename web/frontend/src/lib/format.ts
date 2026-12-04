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

/** "hb1" -> "HB 1", "sjr12" -> "SJR 12" */
export function fmtBill(bill: string): string {
	const m = /^([a-z]+)(\d+)$/i.exec(bill);
	return m ? `${m[1].toUpperCase()} ${m[2]}` : bill.toUpperCase();
}

/** URL segment for a bill: "hb1" -> "HB1" */
export const billSlug = (bill: string) => bill.toUpperCase();

/** "2026-04-15" -> "Apr 15, 2026" (parsed as a local date, no timezone shift) */
export function fmtDate(iso: string, opts: Intl.DateTimeFormatOptions = { month: 'short', day: 'numeric', year: 'numeric' }): string {
	const [y, m, d] = iso.split('-').map(Number);
	return new Date(y, m - 1, d).toLocaleDateString('en-US', opts);
}

export const partyShort = (p: string | null) => (p === 'Democratic' ? 'D' : p === 'Republican' ? 'R' : '—');

const usd0 = new Intl.NumberFormat('en-US', { style: 'currency', currency: 'USD', maximumFractionDigits: 0 });
const usdCompact = new Intl.NumberFormat('en-US', { style: 'currency', currency: 'USD', notation: 'compact', maximumFractionDigits: 1 });

/** $1,234 */
export const fmtMoney = (n: number | null | undefined) => (n == null || !isFinite(n) ? '—' : usd0.format(Math.round(n)));
/** $1.2M, $45K — for axes and tight spaces */
export const fmtMoneyShort = (n: number) => usdCompact.format(n);
