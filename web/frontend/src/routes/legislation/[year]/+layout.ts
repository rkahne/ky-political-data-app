import { error } from '@sveltejs/kit';
import { leg } from '#lib/legislation.ts';

export async function load({ params, fetch }) {
	const year = Number(params.year);
	const sessions = await leg.sessions(fetch);
	const current = sessions.find((s) => s.year === year);
	if (!current) error(404, `No legislative data for ${params.year}`);
	return { year, sessions, current };
}
