import { fund } from '#lib/fundraising.ts';

export async function load({ fetch, url }) {
	const year = Number(url.searchParams.get('year')) || undefined;
	return { year, groups: await fund.outside(fetch, year) };
}
