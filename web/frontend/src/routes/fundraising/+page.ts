import { redirect } from '@sveltejs/kit';
import { fund } from '#lib/fundraising.ts';

/** /fundraising -> the most recent election with filings */
export async function load({ fetch }) {
	const elections = await fund.elections(fetch);
	redirect(307, `/fundraising/${elections[0].election_date}`);
}
