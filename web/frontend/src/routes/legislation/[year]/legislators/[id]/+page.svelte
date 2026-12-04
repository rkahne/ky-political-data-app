<script lang="ts">
	import { page } from '$app/state';
	import { goto } from '$app/navigation';
	import { billSlug, fmtBill } from '#lib/format.ts';
	import { VOTE_LABEL, type VoteCode } from '#lib/legislation.ts';
	import VoteBadge from '#lib/components/leg/VoteBadge.svelte';

	let { data } = $props();
	const l = $derived(data.legislator);

	type Tab = 'votes' | 'sponsored';
	let tab = $state<Tab>(page.url.searchParams.get('tab') === 'sponsored' ? 'sponsored' : 'votes');
	let query = $state('');
	let voteFilter = $state<'all' | VoteCode>('all');

	function setTab(t: Tab) {
		tab = t;
		query = '';
		goto(t === 'votes' ? page.url.pathname : `?tab=${t}`, { state: {}, shallow: true, replace: true });
	}

	const q = $derived(query.toLowerCase().replace(/\b([hs][a-z]{0,2})\s+(\d+)\b/g, '$1$2').trim());
	const match = (bill: string, title: string | null) => !q || bill.includes(q) || (title ?? '').toLowerCase().includes(q);

	const votes = $derived(l.votes.filter((v) => (voteFilter === 'all' || v.vote === voteFilter) && match(v.bill_num, v.title)));
	const sponsored = $derived(l.sponsored.filter((s) => match(s.bill_num, s.title)));
	const tally = $derived(
		l.votes.reduce<Record<string, number>>((acc, v) => ((acc[v.vote] = (acc[v.vote] ?? 0) + 1), acc), {})
	);
	const voteCodes = $derived((Object.keys(VOTE_LABEL) as VoteCode[]).filter((c) => tally[c]));
	const chiefCount = $derived(l.sponsored.filter((s) => s.chief).length);
	const passedCount = $derived(l.sponsored.filter((s) => s.passed).length);
</script>

<svelte:head><title>{l.full_name} · {data.current.session} · Kentucky Political Data</title></svelte:head>

<nav class="crumbs muted"><a href="/legislation/{data.year}/legislators">Legislators</a> › {l.full_name}</nav>

<section class="card profile">
	{#if l.image}<img src={l.image} alt="Portrait of {l.full_name}" referrerpolicy="no-referrer" />{/if}
	<div class="who">
		<h1 class="page-title">{l.full_name}</h1>
		<p class="party-{l.party} meta">{l.party} · {l.chamber} District {l.district}</p>
		{#if l.lrc_link}<a href={l.lrc_link} target="_blank" rel="noopener">Profile on LRC ↗</a>{/if}
	</div>
	<dl class="stats">
		<div><dt>Votes cast</dt><dd>{l.votes.length}</dd></div>
		<div><dt>Nay votes</dt><dd>{tally.NAY ?? 0}</dd></div>
		<div><dt>Bills sponsored</dt><dd>{l.sponsored.length}</dd></div>
		{#if chiefCount}<div><dt>As primary sponsor</dt><dd>{chiefCount}</dd></div>{/if}
		<div><dt>Sponsored &amp; passed</dt><dd>{passedCount}</dd></div>
	</dl>
</section>

<div class="tabs" role="tablist">
	<button role="tab" aria-selected={tab === 'votes'} onclick={() => setTab('votes')}>Votes ({l.votes.length})</button>
	<button role="tab" aria-selected={tab === 'sponsored'} onclick={() => setTab('sponsored')}>Sponsored ({l.sponsored.length})</button>
</div>

<section class="card body">
	<div class="filters">
		<input class="control" type="search" placeholder="Filter by bill number or title…" bind:value={query} aria-label="Filter bills" />
		{#if tab === 'votes'}
			<select class="control" bind:value={voteFilter} aria-label="Filter by vote">
				<option value="all">All votes</option>
				{#each voteCodes as c (c)}<option value={c}>{VOTE_LABEL[c]} ({tally[c]})</option>{/each}
			</select>
		{/if}
	</div>

	{#if tab === 'votes'}
		<table class="list-table">
			<thead><tr><th class="c-bill">Bill</th><th>Title</th><th class="c-vote">Vote</th></tr></thead>
			<tbody>
				{#each votes as v (v.bill_num)}
					<tr>
						<td class="c-bill"><a href="/legislation/{data.year}/bills/{billSlug(v.bill_num)}">{fmtBill(v.bill_num)}</a></td>
						<td>{v.title ?? ''}</td>
						<td class="c-vote"><VoteBadge vote={v.vote} /></td>
					</tr>
				{:else}
					<tr><td colspan="3" class="muted">No votes match.</td></tr>
				{/each}
			</tbody>
		</table>
	{:else}
		{#if l.has_chief_flags}<p class="muted small">★ = primary sponsor</p>{/if}
		<table class="list-table">
			<thead><tr><th class="c-bill">Bill</th><th>Title &amp; last action</th><th class="c-vote">Passed</th></tr></thead>
			<tbody>
				{#each sponsored as s (s.bill_num)}
					<tr>
						<td class="c-bill"><a href="/legislation/{data.year}/bills/{billSlug(s.bill_num)}">{fmtBill(s.bill_num)}</a>{s.chief ? ' ★' : ''}</td>
						<td>
							<div>{s.title ?? ''}</div>
							{#if s.last_action}<div class="muted small">{s.last_action}</div>{/if}
						</td>
						<td class="c-vote">{#if s.passed}<span class="chip ok">Passed</span>{:else}<span class="muted">—</span>{/if}</td>
					</tr>
				{:else}
					<tr><td colspan="3" class="muted">No sponsored bills match.</td></tr>
				{/each}
			</tbody>
		</table>
	{/if}
</section>

<style>
	.crumbs {
		font-size: 13px;
		margin-bottom: 10px;
	}
	.crumbs a {
		color: inherit;
	}
	.profile {
		display: flex;
		gap: 20px;
		align-items: center;
		padding: 20px;
		flex-wrap: wrap;
	}
	.profile img {
		width: 96px;
		height: 120px;
		object-fit: cover;
		border-radius: 8px;
		background: var(--surface-2);
	}
	.meta {
		margin: 0 0 6px;
		font-weight: 600;
	}
	.stats {
		display: flex;
		gap: 24px;
		margin: 0 0 0 auto;
		flex-wrap: wrap;
	}
	.stats div {
		text-align: right;
	}
	dt {
		font-size: 12px;
		color: var(--muted);
	}
	dd {
		margin: 0;
		font-size: 22px;
		font-weight: 700;
		font-variant-numeric: tabular-nums;
	}
	.tabs {
		display: flex;
		gap: 4px;
		margin: 20px 0 0;
	}
	.tabs button {
		padding: 8px 14px;
		border: 1px solid var(--border);
		border-bottom: 0;
		border-radius: 8px 8px 0 0;
		background: var(--surface-2);
		cursor: pointer;
		color: var(--muted);
	}
	.tabs button[aria-selected='true'] {
		background: var(--surface);
		color: var(--text);
		font-weight: 600;
	}
	.body {
		border-top-left-radius: 0;
		padding: 16px;
	}
	.filters {
		display: flex;
		gap: 10px;
		margin-bottom: 12px;
	}
	.filters input {
		max-width: 320px;
	}
	.filters select {
		max-width: 180px;
	}
	.c-bill {
		width: 90px;
		white-space: nowrap;
	}
	.c-bill a {
		font-weight: 700;
		text-decoration: none;
	}
	.c-vote {
		width: 110px;
	}
	.small {
		font-size: 12.5px;
	}
	@media (max-width: 720px) {
		.stats {
			margin-left: 0;
		}
		.stats div {
			text-align: left;
		}
	}
</style>
