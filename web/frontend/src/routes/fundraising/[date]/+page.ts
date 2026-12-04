import { error } from '@sveltejs/kit';
import { fund } from '#lib/fundraising.ts';

export async function load({ params, fetch, url }) {
	const office = url.searchParams.get('office');
	try {
		const [elections, offices, candidates] = await Promise.all([
			fund.elections(fetch),
			fund.offices(fetch, params.date),
			office ? fund.candidates(fetch, params.date, office) : Promise.resolve(null)
		]);
		return { date: params.date, office, elections, offices, candidates };
	} catch (e) {
		const err = e as Error & { status?: number };
		error(err.status ?? 500, err.message);
	}
}
