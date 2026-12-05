<script lang="ts">
	import { goto } from '$app/navigation';
	import { authedCall, session } from '#lib/auth.svelte.ts';

	interface District {
		type: string;
		number: string;
	}
	interface UserRow {
		id: number;
		username: string;
		is_admin: boolean;
		created_at: string | null;
		features: string[];
		districts: District[];
	}
	interface Catalog {
		features: { key: string; label: string }[];
		districts: Record<string, string[]>;
		min_password_length: number;
	}

	let users = $state<UserRow[]>([]);
	let catalog = $state<Catalog | null>(null);
	let error = $state<string | null>(null);
	let notice = $state<string | null>(null);
	let query = $state('');

	// Editor state: null = closed, id null = new user
	let editing = $state<{ id: number | null; username: string; password: string; is_admin: boolean; features: Set<string>; districts: Set<string> } | null>(null);
	let resetPw = $state('');
	let busy = $state(false);

	const key = (d: District) => `${d.type}|${d.number}`;
	const shortType: Record<string, string> = {
		'Council District': 'Council',
		'Senate District': 'Senate',
		'House District': 'House',
		'School Board District': 'School Board'
	};

	$effect(() => {
		if (session.loaded && !session.user) goto('/login?next=/admin');
		else if (session.loaded && session.user && !session.user.is_admin) goto('/elections');
	});

	async function load() {
		try {
			[users, catalog] = await Promise.all([authedCall<UserRow[]>('/admin/users'), authedCall<Catalog>('/admin/catalog')]);
		} catch (e) {
			error = (e as Error).message;
		}
	}
	$effect(() => {
		if (session.user?.is_admin) load();
	});

	const shown = $derived(users.filter((u) => u.username.toLowerCase().includes(query.toLowerCase().trim())));

	function summary(u: UserRow): string {
		if (u.is_admin) return 'Everything';
		const by: Record<string, string[]> = {};
		for (const d of u.districts) (by[d.type] ??= []).push(d.number);
		const parts = Object.entries(by).map(([t, ns]) => `${shortType[t] ?? t} ${ns.join(', ')}`);
		return parts.length ? parts.join(' · ') : 'No districts';
	}

	function generatePassword(): string {
		const alphabet = 'abcdefghjkmnpqrstuvwxyzABCDEFGHJKLMNPQRSTUVWXYZ23456789';
		const bytes = crypto.getRandomValues(new Uint8Array(16));
		return Array.from(bytes, (b) => alphabet[b % alphabet.length]).join('').replace(/(.{4})(?=.)/g, '$1-');
	}

	function openNew() {
		editing = { id: null, username: '', password: generatePassword(), is_admin: false, features: new Set(), districts: new Set() };
		notice = error = null;
	}
	function openEdit(u: UserRow) {
		editing = { id: u.id, username: u.username, password: '', is_admin: u.is_admin, features: new Set(u.features), districts: new Set(u.districts.map(key)) };
		resetPw = '';
		notice = error = null;
	}

	function toggle(set: Set<string>, k: string) {
		set.has(k) ? set.delete(k) : set.add(k);
		editing = editing && { ...editing };
	}
	function setAll(type: string, on: boolean) {
		if (!editing || !catalog) return;
		for (const n of catalog.districts[type]) on ? editing.districts.add(`${type}|${n}`) : editing.districts.delete(`${type}|${n}`);
		editing = { ...editing };
	}

	function accessBody() {
		const e = editing!;
		return {
			is_admin: e.is_admin,
			features: [...e.features],
			districts: [...e.districts].map((k) => {
				const [type, number] = k.split('|');
				return { type, number };
			})
		};
	}

	async function save() {
		if (!editing) return;
		busy = true;
		error = null;
		try {
			if (editing.id === null) {
				await authedCall('/admin/users', { method: 'POST', body: JSON.stringify({ username: editing.username, password: editing.password, ...accessBody() }) });
				notice = `Created ${editing.username}. Send them their temporary password: ${editing.password}`;
			} else {
				await authedCall(`/admin/users/${editing.id}`, { method: 'PUT', body: JSON.stringify(accessBody()) });
				notice = `Saved ${editing.username}.`;
			}
			editing = null;
			await load();
		} catch (e) {
			error = (e as Error).message;
		} finally {
			busy = false;
		}
	}

	async function doReset() {
		if (!editing?.id) return;
		busy = true;
		error = null;
		try {
			await authedCall(`/admin/users/${editing.id}/password`, { method: 'POST', body: JSON.stringify({ password: resetPw }) });
			notice = `Password for ${editing.username} reset to: ${resetPw} (they're signed out everywhere).`;
			resetPw = '';
		} catch (e) {
			error = (e as Error).message;
		} finally {
			busy = false;
		}
	}

	async function remove() {
		if (!editing?.id || !confirm(`Delete ${editing.username}? This can't be undone.`)) return;
		busy = true;
		try {
			await authedCall(`/admin/users/${editing.id}`, { method: 'DELETE' });
			notice = `Deleted ${editing.username}.`;
			editing = null;
			await load();
		} catch (e) {
			error = (e as Error).message;
		} finally {
			busy = false;
		}
	}
</script>

<svelte:head><title>Admin · Kentucky Political Data</title></svelte:head>

{#if session.user?.is_admin}
	<div class="top">
		<div>
			<h1 class="page-title">Users &amp; access</h1>
			<p class="muted sub">Accounts are shared with the KPD Jefferson County (kpd_shiny) app.</p>
		</div>
		<button class="primary" onclick={openNew}>New user</button>
	</div>

	{#if notice}<p class="notice" role="status">{notice}</p>{/if}
	{#if error}<p class="error" role="alert">{error}</p>{/if}

	{#if editing && catalog}
		<section class="card editor" aria-label="Edit user">
			<h2>{editing.id === null ? 'New user' : editing.username}</h2>
			{#if editing.id === null}
				<div class="grid2">
					<div>
						<label class="label" for="nu">Username</label>
						<input id="nu" class="control" bind:value={editing.username} autocomplete="off" />
					</div>
					<div>
						<label class="label" for="np">Temporary password</label>
						<div class="row">
							<input id="np" class="control mono" bind:value={editing.password} autocomplete="off" />
							<button class="btn" onclick={() => editing && (editing.password = generatePassword())}>Generate</button>
						</div>
					</div>
				</div>
			{/if}

			<label class="switch"><input type="checkbox" bind:checked={editing.is_admin} /> Administrator (all sections, all districts, and this page)</label>

			{#if !editing.is_admin}
				<h3>Sections</h3>
				<div class="chips">
					{#each catalog.features as f (f.key)}
						<button class="chip-toggle" aria-pressed={editing.features.has(f.key)} onclick={() => toggle(editing!.features, f.key)}>{f.label}</button>
					{/each}
				</div>

				<h3>Districts</h3>
				{#each Object.entries(catalog.districts) as [type, numbers] (type)}
					<div class="dtype">
						<div class="dhead">
							<strong>{type}</strong>
							<span class="muted small">{numbers.filter((n) => editing!.districts.has(`${type}|${n}`)).length} of {numbers.length}</span>
							<button class="link" onclick={() => setAll(type, true)}>All</button>
							<button class="link" onclick={() => setAll(type, false)}>None</button>
						</div>
						<div class="nums">
							{#each numbers as n (n)}
								<button class="num" aria-pressed={editing.districts.has(`${type}|${n}`)} aria-label="{type} {n}" onclick={() => toggle(editing!.districts, `${type}|${n}`)}>{n}</button>
							{/each}
						</div>
					</div>
				{/each}
			{/if}

			<div class="actions">
				<button class="primary" onclick={save} disabled={busy || (editing.id === null && (!editing.username || editing.password.length < catalog.min_password_length))}>
					{editing.id === null ? 'Create user' : 'Save access'}
				</button>
				<button class="btn" onclick={() => (editing = null)}>Cancel</button>
			</div>

			{#if editing.id !== null}
				<div class="danger">
					<div>
						<label class="label" for="rp">Reset password</label>
						<div class="row">
							<input id="rp" class="control mono" bind:value={resetPw} placeholder="New password" autocomplete="off" />
							<button class="btn" onclick={() => (resetPw = generatePassword())}>Generate</button>
							<button class="btn" onclick={doReset} disabled={busy || resetPw.length < catalog.min_password_length}>Reset</button>
						</div>
					</div>
					{#if editing.id !== session.user.id}
						<button class="btn delete" onclick={remove} disabled={busy}>Delete user</button>
					{/if}
				</div>
			{/if}
		</section>
	{/if}

	<section class="card list">
		<input class="control search" type="search" placeholder="Find a user…" bind:value={query} aria-label="Find a user" />
		<table class="list-table">
			<thead><tr><th>User</th><th>Sections</th><th>Districts</th><th></th></tr></thead>
			<tbody>
				{#each shown as u (u.id)}
					<tr>
						<td><strong>{u.username}</strong>{#if u.is_admin}<span class="chip">Admin</span>{/if}</td>
						<td class="small">
							{u.is_admin ? 'All' : u.features.map((f) => catalog?.features.find((x) => x.key === f)?.label ?? f).join(', ') || '—'}
						</td>
						<td class="small">{summary(u)}</td>
						<td class="right"><button class="btn" onclick={() => openEdit(u)}>Edit</button></td>
					</tr>
				{:else}
					<tr><td colspan="4" class="muted">No users.</td></tr>
				{/each}
			</tbody>
		</table>
	</section>
{/if}

<style>
	.top {
		display: flex;
		justify-content: space-between;
		align-items: flex-start;
		gap: 12px;
		margin-bottom: 12px;
	}
	.sub {
		margin: 0;
	}
	.primary {
		height: 36px;
		padding: 0 16px;
		border: 0;
		border-radius: 8px;
		background: var(--accent);
		color: #fff;
		font-weight: 600;
		cursor: pointer;
	}
	.primary:disabled {
		opacity: 0.5;
		cursor: default;
	}
	.notice {
		padding: 10px 14px;
		border-radius: 8px;
		background: var(--accent-soft);
		color: var(--text);
		overflow-wrap: anywhere;
	}
	.error {
		padding: 10px 14px;
		border-radius: 8px;
		background: color-mix(in srgb, var(--danger) 12%, transparent);
		color: var(--danger);
	}
	.editor {
		padding: 18px;
		margin-bottom: 16px;
	}
	.editor h2 {
		margin: 0 0 12px;
		font-size: 18px;
	}
	.editor h3 {
		font-size: 14px;
		margin: 18px 0 8px;
	}
	.grid2 {
		display: grid;
		grid-template-columns: 1fr 1fr;
		gap: 12px;
		margin-bottom: 12px;
	}
	.row {
		display: flex;
		gap: 6px;
	}
	.row .btn {
		height: 38px;
		white-space: nowrap;
	}
	.mono {
		font-family: ui-monospace, Consolas, monospace;
	}
	.switch {
		display: flex;
		gap: 8px;
		align-items: center;
		font-weight: 600;
	}
	.chips {
		display: flex;
		flex-wrap: wrap;
		gap: 8px;
	}
	.chip-toggle,
	.num {
		border: 1px solid var(--border);
		background: var(--surface);
		border-radius: 999px;
		cursor: pointer;
		font-size: 13.5px;
	}
	.chip-toggle {
		padding: 6px 14px;
	}
	.chip-toggle[aria-pressed='true'],
	.num[aria-pressed='true'] {
		background: var(--accent);
		border-color: var(--accent);
		color: #fff;
		font-weight: 600;
	}
	.dtype {
		margin-bottom: 12px;
	}
	.dhead {
		display: flex;
		gap: 10px;
		align-items: baseline;
		margin-bottom: 6px;
	}
	.link {
		all: unset;
		color: var(--accent);
		cursor: pointer;
		font-size: 13px;
	}
	.link:hover {
		text-decoration: underline;
	}
	.nums {
		display: flex;
		flex-wrap: wrap;
		gap: 6px;
	}
	.num {
		min-width: 38px;
		height: 32px;
		padding: 0 8px;
		font-variant-numeric: tabular-nums;
	}
	.actions {
		display: flex;
		gap: 8px;
		margin-top: 18px;
	}
	.danger {
		display: flex;
		justify-content: space-between;
		align-items: flex-end;
		gap: 12px;
		flex-wrap: wrap;
		margin-top: 20px;
		padding-top: 16px;
		border-top: 1px solid var(--border);
	}
	.delete {
		color: var(--danger);
		border-color: color-mix(in srgb, var(--danger) 40%, var(--border));
	}
	.list {
		padding: 12px;
	}
	.search {
		max-width: 280px;
		margin-bottom: 10px;
	}
	.small {
		font-size: 13px;
	}
	.chip {
		margin-left: 8px;
	}
	.right {
		text-align: right;
	}
	@media (max-width: 720px) {
		.grid2 {
			grid-template-columns: 1fr;
		}
	}
</style>
