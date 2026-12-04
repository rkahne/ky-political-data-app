import { leg } from '#lib/legislation.ts';

export async function load({ params, fetch, url }) {
	const year = Number(params.year);
	const dates = await leg.actionDates(fetch, year);
	const want = url.searchParams.get('date');
	const date = want && dates.includes(want) ? want : (dates[0] ?? null);
	return { dates, date, actions: date ? await leg.actions(fetch, year, date) : [] };
}
