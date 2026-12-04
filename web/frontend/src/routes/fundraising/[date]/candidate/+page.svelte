<script lang="ts">
	import { fmtDate, fmtMoney, fmtPct, titleCase } from '#lib/format.ts';
	import { TYPE_LABEL, outsideHref, type Column, type Contribution, type Expenditure } from '#lib/fundraising.ts';
	import BurnChart from '#lib/components/fund/BurnChart.svelte';
	import DonorHistogram from '#lib/components/fund/DonorHistogram.svelte';
	import CountyGivingMap from '#lib/components/fund/CountyGivingMap.svelte';
	import ItemTable from '#lib/components/fund/ItemTable.svelte';

	let { data } = $props();
	const d = $derived(data.detail);
	const s = $derived(d.summary);
	const election = $derived(data.elections.find((e) => e.election_date === data.date));
	const officeLabel = $derived(titleCase(d.office));
	const officeHref = $derived(`/fundraising/${data.date}?office=${encodeURIComponent(d.office)}`);

	let tab = $state<'contributions' | 'expenditures'>('contributions');
	const outOfState = $derived(d.by_state.reduce((n, x) => n + x.amount, 0));
	const maxState = $derived(Math.max(1, ...d.by_state.map((x) => x.amount)));

	const date = (v: unknown) => (v ? fmtDate(String(v)) : '');
	const money = (v: unknown) => fmtMoney(Number(v));
	const contribCols: Column<Contribution>[] = [
		{ key: 'contributor', label: 'Contributor' },
		{ key: 'amount', label: 'Amount', num: true, fmt: money },
		{ key: 'date', label: 'Received', fmt: date },
		{ key: 'type', label: 'Type', fmt: (v: unknown) => TYPE_LABEL[String(v)] ?? String(v ?? '') },
		{ key: 'city', label: 'City', fmt: (v: unknown) => (v ? titleCase(String(v)) : '') },
		{ key: 'state', label: 'State' },
		{ key: 'occupation', label: 'Occupation' },
		{ key: 'employer', label: 'Employer' }
	];
	const expendCols: Column<Expenditure>[] = [
		{ key: 'recipient', label: 'Paid to' },
		{ key: 'amount', label: 'Amount', num: true, fmt: money },
		{ key: 'date', label: 'Date', fmt: date },
		{ key: 'purpose', label: 'Purpose' },
		{ key: 'code', label: 'Code' }
	];
	const slug = $derived(`${data.date}-${d.candidate}`.toLowerCase());
</script>

<svelte:head><title>{d.name} · Fundraising · Kentucky Political Data</title></svelte:head>

<nav class="crumbs muted">
	<a href="/fundraising/{data.date}">{election?.label ?? data.date}</a> › <a href={officeHref}>{officeLabel}</a> › {d.name}
</nav>
<h1 class="page-title">{d.name}</h1>
<p class="muted sub">{officeLabel}{d.location ? ` · ${titleCase(d.location)}` : ''} · {election?.label}</p>

<section class="tiles" aria-label="Summary">
	<div class="tile hero"><span>Raised</span><strong>{fmtMoney(s.raised)}</strong></div>
	<div class="tile"><span>Spent</span><strong>{fmtMoney(s.spent)}</strong></div>
	<div class="tile"><span>Raised − spent</span><strong>{fmtMoney(s.cash_on_hand)}</strong></div>
	<div class="tile"><span>Unique contributors</span><strong>{s.unique_contributors.toLocaleString()}</strong></div>
	<div class="tile"><span>Average contribution</span><strong>{fmtMoney(s.average_contribution)}</strong></div>
	<div class="tile"><span>From Kentucky</span><strong>{fmtPct(s.raised ? s.from_kentucky / s.raised : null, 0)}</strong></div>
	<div class="tile"><span>Individuals giving $2,000+</span><strong>{s.max_donors}</strong></div>
	<div class="tile"><span>From PACs</span><strong>{fmtMoney(s.pac)}</strong></div>
</section>

<div class="grid">
	<section class="card span2">
		<h2>Money over time</h2>
		<BurnChart points={d.timeline} />
	</section>

	<section class="card">
		<h2>Donor size</h2>
		<p class="muted small">Individual contributors by their total giving to this campaign</p>
		<DonorHistogram buckets={d.distribution} />
	</section>

	<section class="card">
		<h2>Top contributors</h2>
		<ol class="top">
			{#each d.top_contributors.slice(0, 10) as t (t.name)}
				<li>
					<span class="name">{t.name}<span class="muted small">&nbsp;· {TYPE_LABEL[t.type] ?? t.type}{t.city ? `, ${titleCase(t.city)}` : ''}</span></span>
					<span class="num">{fmtMoney(t.amount)}</span>
				</li>
			{:else}
				<li class="muted">No itemized contributors.</li>
			{/each}
		</ol>
	</section>

	<section class="card">
		<h2>Kentucky giving by county</h2>
		<CountyGivingMap counties={d.by_county.counties} />
		{#if d.by_county.unmatched > 0}
			<p class="muted small">{fmtMoney(d.by_county.unmatched)} from Kentucky zip codes that couldn't be matched to a county.</p>
		{/if}
	</section>

	<section class="card">
		<h2>Out-of-state giving</h2>
		<p class="muted small">{fmtMoney(outOfState)} ({fmtPct(s.raised ? outOfState / s.raised : null, 0)} of total)</p>
		<table class="list-table states">
			<tbody>
				{#each d.by_state.slice(0, 12) as x (x.state)}
					<tr>
						<td class="st">{x.state}</td>
						<td><span class="sbar" style:width="{(100 * x.amount) / maxState}%"></span></td>
						<td class="num">{fmtMoney(x.amount)}</td>
					</tr>
				{:else}
					<tr><td class="muted">None</td></tr>
				{/each}
			</tbody>
		</table>
	</section>
</div>

{#if d.outside?.length}
	<section class="card outside">
		<h2>Outside spending in this race</h2>
		<p class="muted small">Independent expenditures reported to KREF that name {d.name}</p>
		<table class="list-table">
			<thead><tr><th>Group</th><th>Position</th><th class="num">Amount</th><th class="num">Reports</th></tr></thead>
			<tbody>
				{#each d.outside as o (o.committee_key + o.position)}
					<tr>
						<td><a href={outsideHref(o.committee_key)}>{o.group}</a></td>
						<td>{o.position === 'Supported' ? 'Supported' : 'Opposed'} {d.name}</td>
						<td class="num">{fmtMoney(o.amount)}</td>
						<td class="num">{o.reports}</td>
					</tr>
				{/each}
			</tbody>
		</table>
	</section>
{/if}

<div class="tabs" role="tablist">
	<button role="tab" aria-selected={tab === 'contributions'} onclick={() => (tab = 'contributions')}>
		Contributions ({d.contributions.length.toLocaleString()})
	</button>
	<button role="tab" aria-selected={tab === 'expenditures'} onclick={() => (tab = 'expenditures')}>
		Expenditures ({d.expenditures.length.toLocaleString()})
	</button>
</div>
<section class="card body">
	{#if tab === 'contributions'}
		<ItemTable rows={d.contributions} columns={contribCols} filename="{slug}-contributions.csv" placeholder="Filter contributions…" />
	{:else}
		<ItemTable rows={d.expenditures} columns={expendCols} filename="{slug}-expenditures.csv" placeholder="Filter expenditures…" />
	{/if}
</section>

<style>
	.crumbs {
		font-size: 13px;
		margin-bottom: 8px;
	}
	.crumbs a {
		color: inherit;
	}
	.sub {
		margin: 0 0 14px;
	}
	.tiles {
		display: grid;
		grid-template-columns: repeat(4, minmax(0, 1fr));
		gap: 10px;
		margin-bottom: 16px;
	}
	.tile {
		background: var(--surface);
		border: 1px solid var(--border);
		border-radius: var(--radius);
		padding: 12px 14px;
		display: flex;
		flex-direction: column;
		gap: 2px;
	}
	.tile span {
		font-size: 12px;
		color: var(--muted);
	}
	.tile strong {
		font-size: 20px;
		font-variant-numeric: tabular-nums;
	}
	.tile.hero strong {
		font-size: 26px;
	}
	.grid {
		display: grid;
		grid-template-columns: repeat(2, minmax(0, 1fr));
		gap: 16px;
	}
	.span2 {
		grid-column: 1 / -1;
	}
	.card {
		padding: 16px;
		min-width: 0;
	}
	h2 {
		font-size: 15px;
		margin: 0 0 8px;
	}
	.small {
		font-size: 12.5px;
	}
	.card > .small {
		margin: -4px 0 10px;
	}
	.top {
		list-style: none;
		margin: 0;
		padding: 0;
	}
	.top li {
		display: flex;
		justify-content: space-between;
		gap: 12px;
		padding: 6px 0;
		border-bottom: 1px solid var(--border);
		font-size: 13.5px;
	}
	.top li:last-child {
		border-bottom: 0;
	}
	.num {
		font-variant-numeric: tabular-nums;
		white-space: nowrap;
		text-align: right;
	}
	.states td {
		padding: 5px 8px;
		border: 0;
	}
	.st {
		width: 40px;
		font-weight: 600;
	}
	.sbar {
		display: block;
		height: 8px;
		min-width: 2px;
		border-radius: 0 4px 4px 0;
		background: #2a78d6;
	}
	@media (prefers-color-scheme: dark) {
		.sbar {
			background: #3987e5;
		}
	}
	.tabs {
		display: flex;
		gap: 4px;
		margin-top: 20px;
	}
	.outside {
		margin-top: 16px;
	}
	.tabs button {
		padding: 8px 14px;
		border: 1px solid var(--border);
		border-bottom: 0;
		border-radius: 8px 8px 0 0;
		background: var(--surface-2);
		color: var(--muted);
		cursor: pointer;
	}
	.tabs button[aria-selected='true'] {
		background: var(--surface);
		color: var(--text);
		font-weight: 600;
	}
	.body {
		border-top-left-radius: 0;
	}
	@media (max-width: 900px) {
		.grid {
			grid-template-columns: 1fr;
		}
		.tiles {
			grid-template-columns: repeat(2, minmax(0, 1fr));
		}
	}
</style>
