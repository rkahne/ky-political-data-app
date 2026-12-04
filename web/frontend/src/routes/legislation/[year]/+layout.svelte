<script lang="ts">
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import { fmtDate } from '#lib/format.ts';

	let { data, children } = $props();

	const base = $derived(`/legislation/${data.year}`);
	const sub = $derived(page.url.pathname.slice(base.length)); // '', '/bills/HB1', '/legislators/12', '/actions'
	const section = $derived(sub.startsWith('/legislators') ? 'legislators' : sub.startsWith('/actions') ? 'actions' : 'bills');

	// Switching sessions keeps you in the same section (bill numbers and member
	// rosters differ between sessions, so detail pages fall back to the list —
	// except a legislator, who usually served in both).
	function switchSession(year: number) {
		const target =
			section === 'legislators' ? `/legislation/${year}${sub}` : section === 'actions' ? `/legislation/${year}/actions` : `/legislation/${year}`;
		goto(target);
	}

	const tabs = [
		{ id: 'bills', label: 'Bills', href: '' },
		{ id: 'legislators', label: 'Legislators', href: '/legislators' },
		{ id: 'actions', label: 'Daily actions', href: '/actions' }
	];
</script>

<div class="leg-head">
	<div class="session">
		<label class="label" for="session">Session</label>
		<select id="session" class="control" value={data.year} onchange={(e) => switchSession(Number(e.currentTarget.value))}>
			{#each data.sessions as s (s.year)}
				<option value={s.year}>{s.session}</option>
			{/each}
		</select>
	</div>
	<nav class="subnav" aria-label="Legislation">
		{#each tabs as t (t.id)}
			<a href={base + t.href} aria-current={section === t.id ? 'page' : undefined}>{t.label}</a>
		{/each}
	</nav>
	{#if data.current.updated}
		<span class="updated muted">Updated {fmtDate(data.current.updated, { month: 'long', day: 'numeric', year: 'numeric' })}</span>
	{/if}
</div>

{@render children()}

<style>
	.leg-head {
		display: flex;
		align-items: flex-end;
		gap: 20px;
		flex-wrap: wrap;
		margin-bottom: 16px;
	}
	.session {
		width: 240px;
	}
	.subnav {
		display: flex;
		gap: 4px;
		border-bottom: 1px solid var(--border);
	}
	.subnav a {
		padding: 8px 12px;
		color: var(--muted);
		text-decoration: none;
		border-bottom: 2px solid transparent;
		margin-bottom: -1px;
	}
	.subnav a:hover {
		color: var(--text);
	}
	.subnav a[aria-current='page'] {
		color: var(--accent);
		border-bottom-color: var(--accent);
		font-weight: 600;
	}
	.updated {
		margin-left: auto;
		font-size: 13px;
		padding-bottom: 8px;
	}
	@media (max-width: 720px) {
		.session {
			width: 100%;
		}
		.updated {
			margin-left: 0;
		}
	}
</style>
