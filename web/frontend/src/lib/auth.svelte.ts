// Signed-in user, shared across the app. The API enforces every permission;
// this only decides what to show.

export interface Me {
	id: number;
	username: string;
	is_admin: boolean;
	features: string[];
	/** null for admins (all districts) */
	districts: Record<string, string[]> | null;
}

export const session = $state<{ user: Me | null; loaded: boolean }>({ user: null, loaded: false });

async function call<T>(path: string, init?: RequestInit): Promise<T> {
	const res = await fetch(`/api${path}`, {
		...init,
		headers: init?.body ? { 'Content-Type': 'application/json' } : undefined
	});
	if (!res.ok) {
		const body = await res.json().catch(() => ({}));
		const detail = typeof body.detail === 'string' ? body.detail : `Request failed (${res.status})`;
		throw Object.assign(new Error(detail), { status: res.status });
	}
	return res.json() as Promise<T>;
}

export async function refreshSession(): Promise<Me | null> {
	try {
		session.user = await call<Me | null>('/auth/me');
	} catch {
		session.user = null;
	}
	session.loaded = true;
	return session.user;
}

export async function signIn(username: string, password: string): Promise<Me> {
	const me = await call<Me>('/auth/login', { method: 'POST', body: JSON.stringify({ username, password }) });
	session.user = me;
	session.loaded = true;
	return me;
}

export async function signOut(): Promise<void> {
	await call('/auth/logout', { method: 'POST' }).catch(() => {});
	session.user = null;
}

export const changePassword = (current_password: string, new_password: string) =>
	call('/auth/password', { method: 'POST', body: JSON.stringify({ current_password, new_password }) });

export const can = (feature: string) => !!session.user && (session.user.is_admin || session.user.features.includes(feature));
export const hasDistrictAccess = () => can('district_elections') || can('district_demographics');

export { call as authedCall };
