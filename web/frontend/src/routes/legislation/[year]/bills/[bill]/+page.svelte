<script lang="ts">
	import { fmtBill, fmtDate } from '#lib/format.ts';
	import SponsorList from '#lib/components/leg/SponsorList.svelte';
	import BillStatus from '#lib/components/leg/BillStatus.svelte';
	import ChamberVote from '#lib/components/leg/ChamberVote.svelte';

	let { data } = $props();
	const b = $derived(data.bill);
	const origin = $derived(b.bill_num.startsWith('h') ? 'House' : 'Senate');
	const chiefCount = $derived(b.sponsors.filter((s) => s.chief).length);
	// House first for House bills, Senate first for Senate bills
	const chambers = $derived((origin === 'House' ? (['house', 'senate'] as const) : (['senate', 'house'] as const)).filter((c) => b.votes[c]));
</script>

<svelte:head><title>{fmtBill(b.bill_num)} ({data.year}) · Kentucky Political Data</title></svelte:head>

<nav class="crumbs muted"><a href="/legislation/{data.year}">{data.current.session}</a> › {fmtBill(b.bill_num)}</nav>

<section class="card head">
	<div class="title-row">
		<div>
			<h1 class="page-title">{fmtBill(b.bill_num)}</h1>
			<p class="bill-title">{b.title}</p>
		</div>
		<a class="btn lrc" href={b.lrc_url} target="_blank" rel="noopener">View on LRC ↗</a>
	</div>
	<BillStatus {...b} {origin} />
	{#if b.last_action}<p class="muted last">Last action: {b.last_action}</p>{/if}

	<div class="block">
		<span class="label">Sponsors{chiefCount ? ' (★ primary)' : ''}</span>
		<SponsorList sponsors={b.sponsors} year={data.year} />
	</div>
	{#if b.summary}
		<div class="block">
			<span class="label">Summary</span>
			<p class="summary">{b.summary}</p>
		</div>
	{/if}
</section>

<h2 class="section-title">Votes</h2>
{#if chambers.length}
	<p class="muted note">The recorded vote is the final passage vote, or the veto override vote if that came last.</p>
	<div class="votes">
		{#each chambers as c (c)}
			<ChamberVote chamber={c === 'house' ? 'House' : 'Senate'} summary={b.votes[c]!.summary} members={b.votes[c]!.members} year={data.year} />
		{/each}
	</div>
{:else}
	<p class="muted">No floor votes recorded for this bill.</p>
{/if}

<h2 class="section-title">Actions</h2>
<section class="card">
	<ol class="timeline">
		{#each b.actions as a, i (i)}
			<li>
				<time datetime={a.date}>{fmtDate(a.date)}</time>
				<span>{a.action}</span>
			</li>
		{:else}
			<li class="muted">No actions recorded.</li>
		{/each}
	</ol>
</section>

<style>
	.crumbs {
		font-size: 13px;
		margin-bottom: 10px;
	}
	.crumbs a {
		color: inherit;
	}
	.head {
		padding: 20px;
	}
	.title-row {
		display: flex;
		justify-content: space-between;
		gap: 16px;
		align-items: flex-start;
		margin-bottom: 10px;
	}
	.bill-title {
		margin: 0;
		font-size: 16px;
	}
	.lrc {
		display: inline-flex;
		align-items: center;
		text-decoration: none;
		color: var(--text);
		white-space: nowrap;
	}
	.last {
		margin: 8px 0 0;
		font-size: 13px;
	}
	.block {
		margin-top: 16px;
	}
	.summary {
		margin: 0;
		max-width: 80ch;
	}
	.section-title {
		font-size: 17px;
		margin: 24px 0 8px;
	}
	.note {
		margin: -4px 0 10px;
		font-size: 13px;
	}
	.votes {
		display: grid;
		grid-template-columns: repeat(auto-fit, minmax(340px, 1fr));
		gap: 16px;
	}
	.card:not(.head) {
		padding: 8px 16px;
	}
	.timeline {
		list-style: none;
		margin: 0;
		padding: 0;
	}
	.timeline li {
		display: grid;
		grid-template-columns: 110px 1fr;
		gap: 12px;
		padding: 8px 0;
		border-bottom: 1px solid var(--border);
		font-size: 14px;
	}
	.timeline li:last-child {
		border-bottom: 0;
	}
	time {
		color: var(--muted);
		font-variant-numeric: tabular-nums;
		white-space: nowrap;
	}
</style>
