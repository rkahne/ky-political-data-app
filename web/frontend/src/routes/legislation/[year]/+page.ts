import { leg } from '#lib/legislation.ts';

export async function load({ params, fetch }) {
	return { bills: await leg.bills(fetch, Number(params.year)) };
}
