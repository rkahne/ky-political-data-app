// Typed client for /api/fundraising (see web/api/app/routers/fundraising.py).

type Fetch = typeof fetch;

export interface FundElection {
	election_date: string;
	label: string;
	types: string[];
	candidates: number;
	raised: number;
}

export interface Office {
	office_sought: string;
	label: string;
	candidates: number;
	raised: number;
}

export interface OfficeGroup {
	group: string;
	options: Office[];
}

export interface CandidateTotal {
	candidate: string;
	name: string;
	location: string | null;
	raised: number;
	spent: number;
	contributions: number;
}

export interface Summary {
	raised: number;
	spent: number;
	cash_on_hand: number;
	contributions: number;
	unique_contributors: number;
	average_contribution: number | null;
	from_kentucky: number;
	max_donors: number;
	pac: number;
}

export interface Contribution {
	contributor: string | null;
	amount: number;
	date: string | null;
	city: string | null;
	state: string | null;
	zip: string | null;
	occupation: string | null;
	employer: string | null;
	mode: string | null;
	type: string | null;
}

export interface Expenditure {
	recipient: string | null;
	amount: number;
	date: string | null;
	purpose: string | null;
	occupation: string | null;
	code: string | null;
}

export interface CandidateDetail {
	candidate: string;
	name: string;
	office: string;
	location: string | null;
	election_date: string;
	summary: Summary;
	timeline: { date: string; raised: number; spent: number }[];
	distribution: { min: number; max: number | null; donors: number; amount: number }[];
	by_county: { counties: { county: string; amount: number; contributions: number }[]; unmatched: number };
	by_state: { state: string; amount: number; contributions: number }[];
	top_contributors: { name: string; type: string; amount: number; contributions: number; city: string; state: string }[];
	/** Independent expenditures for / against this candidate in this election */
	outside: { committee_key: string; group: string; position: 'Supported' | 'Opposed'; amount: number; reports: number }[];
	contributions: Contribution[];
	expenditures: Expenditure[];
}

export interface OutsideGroup {
	committee_key: string;
	committee: string;
	committee_type: string;
	raised: number;
	spent: number;
	contributions: number;
	expenditures: number;
	ie_support: number;
	ie_oppose: number;
}

export interface OutsideTarget {
	candidate: string;
	office: string;
	election_date: string;
	position: 'Supported' | 'Opposed';
	amount: number;
	reports: number;
}

export interface OutsideDetail extends Omit<OutsideGroup, 'contributions' | 'expenditures'> {
	summary: {
		raised: number;
		spent: number;
		contributions: number;
		unique_contributors: number;
		from_kentucky: number;
		from_organizations: number;
		ie_support: number;
		ie_oppose: number;
	};
	timeline: { date: string; raised: number; spent: number }[];
	top_contributors: CandidateDetail['top_contributors'];
	by_state: CandidateDetail['by_state'];
	targets: OutsideTarget[];
	top_recipients: { recipient: string; amount: number; payments: number }[];
	contributions: { contributor: string | null; amount: number; date: string | null; city: string | null; state: string | null; occupation: string | null; employer: string | null; type: string | null }[];
	expenditures: { recipient: string | null; amount: number; date: string | null; purpose: string | null; ie: boolean | null; code: string | null }[];
	ie_reports: { candidate: string; office: string; position: string; amount: number; date: string | null; paid_to: string | null; election_date: string }[];
}

async function get<T>(f: Fetch, path: string): Promise<T> {
	const res = await f(`/api/fundraising${path}`);
	if (!res.ok) {
		const body = await res.json().catch(() => ({}));
		throw Object.assign(new Error(body.detail ?? `Request failed (${res.status})`), { status: res.status });
	}
	return res.json() as Promise<T>;
}

export const fund = {
	outside: (f: Fetch, year?: number) => get<OutsideGroup[]>(f, `/outside${year ? `?year=${year}` : ''}`),
	outsideGroup: (f: Fetch, key: string) => get<OutsideDetail>(f, `/outside/${encodeURIComponent(key)}`),
	elections: (f: Fetch) => get<FundElection[]>(f, '/elections'),
	offices: (f: Fetch, date: string) => get<OfficeGroup[]>(f, `/${date}/offices`),
	candidates: (f: Fetch, date: string, office: string) =>
		get<CandidateTotal[]>(f, `/${date}/candidates?office=${encodeURIComponent(office)}`),
	candidate: (f: Fetch, date: string, office: string, candidate: string) =>
		get<CandidateDetail>(
			f,
			`/${date}/candidate?office=${encodeURIComponent(office)}&candidate=${encodeURIComponent(candidate)}`
		)
};

/** Column spec for the itemized tables (ItemTable.svelte) */
export interface Column<R> {
	key: keyof R & string;
	label: string;
	num?: boolean;
	fmt?: (v: unknown) => string;
}

export const outsideHref = (key: string) => `/fundraising/outside/${encodeURIComponent(key)}`;

export const candidateHref = (date: string, office: string, candidate: string) =>
	`/fundraising/${date}/candidate?${new URLSearchParams({ office, c: candidate })}`;

/** KREF contribution types, humanized */
export const TYPE_LABEL: Record<string, string> = {
	INDIVIDUAL: 'Individual',
	UNITEMIZED: 'Unitemized',
	CANDIDATE: 'Candidate',
	KYPAC: 'PAC',
	CASH: 'Cash',
	OTHER_CANDIDATES: 'Other candidate',
	ANONYMOUS: 'Anonymous',
	OTHER: 'Other',
	CONTRIBUTINGORGANIZATION: 'Organization',
	CANDIDATE_DEBT_ASSUMPTION: 'Candidate debt assumption',
	EXECUTIVECOMM: 'Party executive committee',
	INTEREST: 'Interest',
	CAUCUS_CAMP_COMM: 'Caucus campaign committee',
	BALANCE_CARRYFORWARD: 'Balance carried forward'
};
