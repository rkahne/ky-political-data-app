import { leg } from '#lib/legislation.ts';

export async function load({ params, fetch }) {
	return { legislators: await leg.legislators(fetch, Number(params.year)) };
}
