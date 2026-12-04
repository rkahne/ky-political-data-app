import { redirect } from '@sveltejs/kit';
import { leg } from '#lib/legislation.ts';

/** /legislation -> the most recent session */
export async function load({ fetch }) {
	const sessions = await leg.sessions(fetch);
	redirect(307, `/legislation/${sessions[0].year}`);
}
