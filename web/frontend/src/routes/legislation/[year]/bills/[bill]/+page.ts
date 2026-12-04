import { error } from '@sveltejs/kit';
import { leg } from '#lib/legislation.ts';

export async function load({ params, fetch }) {
	try {
		return { bill: await leg.bill(fetch, Number(params.year), params.bill) };
	} catch (e) {
		const err = e as Error & { status?: number };
		error(err.status ?? 500, err.message);
	}
}
