// Typed client for the FastAPI backend (web/api).

export type Election = 'general' | 'primary';
export type Level = 'county' | 'precinct';

export interface YearInfo {
	year: number;
	elections: Election[];
}

export interface RaceOption {
	race: string;
	/** Primaries only: DEM | REP | __UNLABELED__ | __ALL__ */
	party: string | null;
	label: string;
	/** Set when the race name covers several separate county contests: this contest's counties */
	counties?: string[] | null;
}

export interface RaceGroup {
	group: string;
	options: RaceOption[];
}

export interface Candidate {
	candidate: string;
	/** Color code: party (general) or IND<rank> (primary) */
	code: string | null;
	votes: number;
	pct: number;
	color: string | null;
}

export interface Unit {
	id: string;
	total: number;
	winner: string | null;
	code: string | null;
	share: number | null;
	fill: string;
	votes: Record<string, number>;
}

export interface CountyUnit extends Unit {
	county: string;
	countyfp: string | null;
}

export interface PrecinctUnit extends Unit {
	county: string;
	precinct: string;
}

export interface Results {
	year: number;
	election: Election;
	race: string;
	party: string | null;
	candidates: Candidate[];
	counties: CountyUnit[];
	precincts: PrecinctUnit[];
	all_counties: string[];
	precinct_layer: string;
}

export interface CountyFeature {
	type: 'Feature';
	id: string;
	properties: { county: string; countyfp: string };
	geometry: { type: 'Polygon' | 'MultiPolygon'; coordinates: unknown };
}

export interface CountyCollection {
	type: 'FeatureCollection';
	features: CountyFeature[];
}

async function get<T>(path: string, signal?: AbortSignal): Promise<T> {
	const res = await fetch(`/api${path}`, { signal });
	if (!res.ok) throw new Error(`${res.status}: ${await res.text()}`);
	return res.json() as Promise<T>;
}

export const api = {
	years: () => get<YearInfo[]>('/elections/years'),

	races: (year: number, election: Election, signal?: AbortSignal) =>
		get<RaceGroup[]>(`/elections/${year}/${election}/races`, signal),

	results(
		year: number,
		election: Election,
		race: string,
		party: string | null,
		counties: string[],
		signal?: AbortSignal
	) {
		const q = new URLSearchParams({ race });
		if (party) q.set('party', party);
		for (const c of counties) q.append('county', c);
		return get<Results>(`/elections/${year}/${election}/results?${q}`, signal);
	},

	counties: () => get<CountyCollection>('/geo/counties')
};

export const tileUrl = (year: number) =>
	`${location.origin}/api/tiles/precincts/${year}/{z}/{x}/{y}.pbf`;
