// Client for /api/districts (sign-in required; see web/api/app/routers/districts.py).
import { authedCall } from '#lib/auth.svelte.ts';
import type { RaceGroup, Results } from '#lib/api.ts';

export interface DistrictOptions {
	districts: Record<string, string[]>;
	sections: ('district_elections' | 'district_demographics')[];
}

export interface TrendPoint {
	year: number;
	national: number | null;
	county: number | null;
	district: number | null;
}

export interface DemoRow {
	label: string;
	count: number;
	share: number | null;
	kentucky: number | null;
}

export interface Demographics {
	population: number | null;
	median_age: number | null;
	median_income: number | null;
	kentucky: { median_age: number | null; median_income: number | null };
	race: DemoRow[];
	education: DemoRow[];
	blockgroups: { type: 'FeatureCollection'; features: { id: string; properties: Record<string, number | string | null>; geometry: unknown }[] };
}

export type DistrictResults = Results & {
	shapes: { type: 'FeatureCollection'; features: { id: string; properties: Record<string, unknown>; geometry: unknown }[] };
};

const base = (type: string, n: string) => `/districts/${encodeURIComponent(type)}/${encodeURIComponent(n)}`;

export const dist = {
	options: () => authedCall<DistrictOptions>('/districts/options'),
	years: (t: string, n: string) => authedCall<{ year: number; elections: string[] }[]>(`${base(t, n)}/elections`),
	races: (t: string, n: string, year: number, election: string) =>
		authedCall<RaceGroup[]>(`${base(t, n)}/races?year=${year}&election=${election}`),
	results: (t: string, n: string, year: number, election: string, race: string, party: string | null) =>
		authedCall<DistrictResults>(
			`${base(t, n)}/results?${new URLSearchParams({ year: String(year), election, race, ...(party ? { party } : {}) })}`
		),
	trend: (t: string, n: string) => authedCall<{ president: TrendPoint[]; house: TrendPoint[] }>(`${base(t, n)}/trend`),
	demographics: (t: string, n: string) => authedCall<Demographics>(`${base(t, n)}/demographics`)
};

export const DEMO_VARS = [
	{ key: 'pct_white', label: '% White', kind: 'pct' },
	{ key: 'pct_black', label: '% Black', kind: 'pct' },
	{ key: 'pct_asian', label: '% Asian', kind: 'pct' },
	{ key: 'pct_hispanic', label: '% Hispanic', kind: 'pct' },
	{ key: 'pct_bachelors_plus', label: "% Bachelor's or higher", kind: 'pct' },
	{ key: 'median_age', label: 'Median age', kind: 'num' },
	{ key: 'median_income', label: 'Median household income', kind: 'usd' }
] as const;
