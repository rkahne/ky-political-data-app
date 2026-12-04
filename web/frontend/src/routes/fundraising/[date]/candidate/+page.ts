import { error } from '@sveltejs/kit';
import { fund } from '#lib/fundraising.ts';

export async function load({ params, fetch, url }) {
	const office = url.searchParams.get('office');
	const candidate = url.searchParams.get('c');
	if (!office || !candidate) error(400, 'Missing office or candidate');
	try {
		const [elections, detail] = await Promise.all([
			fund.elections(fetch),
			fund.candidate(fetch, params.date, office, candidate)
		]);
		return { date: params.date, elections, detail };
	} catch (e) {
		const err = e as Error & { status?: number };
		error(err.status ?? 500, err.message);
	}
}
