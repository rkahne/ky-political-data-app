import { error } from '@sveltejs/kit';
import { fund } from '#lib/fundraising.ts';

export async function load({ params, fetch }) {
	try {
		return { group: await fund.outsideGroup(fetch, params.key) };
	} catch (e) {
		const err = e as Error & { status?: number };
		error(err.status ?? 500, err.message);
	}
}
