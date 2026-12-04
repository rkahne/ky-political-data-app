// Typed client for /api/legislation (see web/api/app/routers/legislation.py).

type Fetch = typeof fetch;

export interface Session {
	year: number;
	session: string;
	bills: number;
	/** Last scrape date (current session only) */
	updated?: string;
}

export interface Sponsor {
	id: number;
	name: string | null;
	party: string | null;
	chief: boolean;
}

export interface BillSummary {
	bill_num: string;
	title: string;
	summary: string | null;
	last_action: string | null;
	passed_house: boolean;
	passed_senate: boolean;
	passed: boolean;
	veto: boolean;
	sponsors: Sponsor[];
	dem: number;
	rep: number;
	chamber: 'House' | 'Senate';
	type: 'bill' | 'resolution';
}

export type VoteCode = 'YEA' | 'NAY' | 'PASS' | 'NV' | 'OTH';

export interface VoteSummaryRow {
	vote: VoteCode;
	Democratic: number;
	Republican: number;
	Other: number;
	total: number;
}

export interface MemberVote {
	id: number;
	name: string | null;
	party: string | null;
	district: number | null;
	vote: VoteCode;
}

export interface BillDetail extends Omit<BillSummary, 'dem' | 'rep' | 'chamber' | 'type'> {
	index_headings: string | null;
	actions: { date: string; action: string }[];
	votes: Partial<Record<'house' | 'senate', { summary: VoteSummaryRow[]; members: MemberVote[] }>>;
	lrc_url: string;
}

export interface Legislator {
	id: number;
	name: string;
	full_name: string;
	party: string;
	chamber: 'House' | 'Senate';
	district: number;
	image: string | null;
	/** Serves in the latest session (only current members have photos / LRC links) */
	current: boolean;
}

export interface LegislatorDetail extends Legislator {
	lrc_link: string | null;
	votes: { bill_num: string; vote: VoteCode; title: string | null }[];
	sponsored: { bill_num: string; chief: boolean; title: string | null; passed: boolean | null; last_action: string | null }[];
	has_chief_flags: boolean;
}

export interface DayActions {
	bill_num: string;
	title: string | null;
	actions: string[];
}

async function get<T>(f: Fetch, path: string): Promise<T> {
	const res = await f(`/api/legislation${path}`);
	if (!res.ok) {
		const body = await res.json().catch(() => ({}));
		throw Object.assign(new Error(body.detail ?? `Request failed (${res.status})`), { status: res.status });
	}
	return res.json() as Promise<T>;
}

export const leg = {
	sessions: (f: Fetch) => get<Session[]>(f, '/sessions'),
	bills: (f: Fetch, year: number) => get<BillSummary[]>(f, `/${year}/bills`),
	bill: (f: Fetch, year: number, bill: string) => get<BillDetail>(f, `/${year}/bills/${encodeURIComponent(bill)}`),
	legislators: (f: Fetch, year: number) => get<Legislator[]>(f, `/${year}/legislators`),
	legislator: (f: Fetch, year: number, id: number) => get<LegislatorDetail>(f, `/${year}/legislators/${id}`),
	actionDates: (f: Fetch, year: number) => get<string[]>(f, `/${year}/action-dates`),
	actions: (f: Fetch, year: number, date: string) => get<DayActions[]>(f, `/${year}/actions?date=${date}`)
};

export const VOTE_LABEL: Record<VoteCode, string> = {
	YEA: 'Yea',
	NAY: 'Nay',
	PASS: 'Pass',
	NV: 'Not voting',
	OTH: 'Other'
};
