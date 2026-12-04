import { error } from '@sveltejs/kit';
import { leg } from '#lib/legislation.ts';

export async function load({ params, fetch }) {
	try {
		return { legislator: await leg.legislator(fetch, Number(params.year), Number(params.id)) };
	} catch (e) {
		const err = e as Error & { status?: number };
		error(err.status ?? 500, err.message);
	}
}
