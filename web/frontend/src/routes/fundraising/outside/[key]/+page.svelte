<script lang="ts">
	import { fmtDate, fmtMoney, fmtPct, titleCase } from '#lib/format.ts';
	import { TYPE_LABEL, type Column, type OutsideDetail } from '#lib/fundraising.ts';
	import BurnChart from '#lib/components/fund/BurnChart.svelte';
	import ItemTable from '#lib/components/fund/ItemTable.svelte';

	let { data } = $props();
	const g = $derived(data.group);
	const s = $derived(g.summary);
	const reportsReceipts = $derived(g.contributions.length > 0);
	const reportsSpending = $derived(g.expenditures.length > 0);
	let allTargets = $state(false);
	const targets = $derived(allTargets ? g.targets : g.targets.slice(0, 15));
	const maxTarget = $derived(Math.max(1, ...g.targets.map((t) => t.amount)));

	let tab = $state<'contributions' | 'expenditures' | 'ie'>('contributions');
	$effect(() => {
		if (!reportsReceipts && tab === 'contributions') tab = g.expenditures.length ? 'expenditures' : 'ie';
	});

	const date = (v: unknown) => (v ? fmtDate(String(v)) : '');
	const money = (v: unknown) => fmtMoney(Number(v));
	type C = OutsideDetail['contributions'][number];
	type E = OutsideDetail['expenditures'][number];
	type R = OutsideDetail['ie_reports'][number];
	const contribCols: Column<C>[] = [
		{ key: 'contributor', label: 'Contributor' },
		{ key: 'amount', label: 'Amount', num: true, fmt: money },
		{ key: 'date', label: 'Received', fmt: date },
		{ key: 'type', label: 'Type', fmt: (v: unknown) => TYPE_LABEL[String(v)] ?? String(v ?? '') },
		{ key: 'city', label: 'City', fmt: (v: unknown) => (v ? titleCase(String(v)) : '') },
		{ key: 'state', label: 'State' },
		{ key: 'employer', label: 'Employer' }
	];
	const expendCols: Column<E>[] = [
		{ key: 'recipient', label: 'Paid to' },
		{ key: 'amount', label: 'Amount', num: true, fmt: money },
		{ key: 'date', label: 'Date', fmt: date },
		{ key: 'purpose', label: 'Purpose' },
		{ key: 'ie', label: 'Independent expenditure', fmt: (v: unknown) => (v === true ? 'Yes' : v === false ? 'No' : '') }
	];
	const ieCols: Column<R>[] = [
		{ key: 'candidate', label: 'Candidate' },
		{ key: 'position', label: 'Position' },
		{ key: 'amount', label: 'Amount', num: true, fmt: money },
		{ key: 'date', label: 'Date', fmt: date },
		{ key: 'office', label: 'Office', fmt: (v: unknown) => titleCase(String(v ?? '')) },
		{ key: 'paid_to', label: 'Paid to' }
	];
	const slug = $derived(g.committee_key.toLowerCase());
</script>

<svelte:head><title>{g.committee} · Outside groups · Kentucky Political Data</title></svelte:head>

<nav class="crumbs muted"><a href="/fundraising/outside">Outside groups</a> › {g.committee}</nav>
<h1 class="page-title">{g.committee}</h1>
<p class="muted sub">{g.committee_type}</p>

<section class="tiles" aria-label="Summary">
	<div class="tile hero"><span>Raised</span><strong>{reportsReceipts ? fmtMoney(s.raised) : 'Not reported'}</strong></div>
	<div class="tile"><span>Spent</span><strong>{reportsSpending ? fmtMoney(s.spent) : 'Not reported'}</strong></div>
	<div class="tile"><span>For candidates (IE reports)</span><strong>{fmtMoney(s.ie_support)}</strong></div>
	<div class="tile"><span>Against candidates (IE reports)</span><strong>{fmtMoney(s.ie_oppose)}</strong></div>
	{#if reportsReceipts}
		<div class="tile"><span>Contributions</span><strong>{s.contributions.toLocaleString()}</strong></div>
		<div class="tile"><span>Unique contributors</span><strong>{s.unique_contributors.toLocaleString()}</strong></div>
		<div class="tile"><span>From organizations</span><strong>{fmtPct(s.raised ? s.from_organizations / s.raised : null, 0)}</strong></div>
		<div class="tile"><span>From Kentucky</span><strong>{fmtPct(s.raised ? s.from_kentucky / s.raised : null, 0)}</strong></div>
	{/if}
</section>
{#if !reportsReceipts || !reportsSpending}
	<p class="muted small">
		This group hasn't filed {!reportsReceipts && !reportsSpending ? 'contribution or expenditure' : !reportsReceipts ? 'contribution' : 'expenditure'}
		reports with KREF{g.targets.length ? '; its independent-expenditure reports are shown below' : ''}. National groups usually report to the FEC or IRS instead.
	</p>
{/if}

<div class="grid">
	{#if g.timeline.length}
		<section class="card span2">
			<h2>Money over time</h2>
			<BurnChart points={g.timeline} />
		</section>
	{/if}

	<section class="card span2">
		<h2>Candidates supported and opposed</h2>
		{#if g.targets.length}
			<table class="list-table">
				<thead><tr><th>Candidate</th><th>Office</th><th>Position</th><th class="c-bar">Amount</th></tr></thead>
				<tbody>
					{#each targets as t, i (i)}
						<tr>
							<td class="who">{t.candidate}</td>
							<td>{titleCase(t.office ?? '')}<div class="muted small">{fmtDate(t.election_date)} election</div></td>
							<td><span class="pos">{t.position === 'Supported' ? 'Supported' : 'Opposed'}</span></td>
							<td class="c-bar">
								<div class="bar-cell">
									<span class="bar"><span style:width="{(100 * t.amount) / maxTarget}%"></span></span>
									<span class="num">{fmtMoney(t.amount)}</span>
								</div>
							</td>
						</tr>
					{/each}
				</tbody>
			</table>
			{#if g.targets.length > 15}
				<div class="more">
					<button class="btn" onclick={() => (allTargets = !allTargets)}>
						{allTargets ? 'Show top 15' : `Show all ${g.targets.length}`}
					</button>
				</div>
			{/if}
		{:else}
			<p class="muted">No independent-expenditure reports naming candidates. (KREF's IE reports start with the December 2025 special election.)</p>
		{/if}
	</section>

	{#if reportsReceipts}
		<section class="card">
			<h2>Top contributors</h2>
			<ol class="top">
				{#each g.top_contributors.slice(0, 12) as t (t.name)}
					<li>
						<span>{t.name}<span class="muted small">&nbsp;· {TYPE_LABEL[t.type] ?? t.type}{t.city ? `, ${titleCase(t.city)}` : ''}{t.state && t.state !== 'KY' ? ` ${t.state}` : ''}</span></span>
						<span class="num">{fmtMoney(t.amount)}</span>
					</li>
				{/each}
			</ol>
		</section>
	{/if}

	<section class="card" class:span2={!reportsReceipts}>
		<h2>Where the money went</h2>
		<ol class="top">
			{#each g.top_recipients.slice(0, 12) as r (r.recipient)}
				<li>
					<span>{r.recipient}<span class="muted small">&nbsp;· {r.payments} payment{r.payments > 1 ? 's' : ''}</span></span>
					<span class="num">{fmtMoney(r.amount)}</span>
				</li>
			{:else}
				<li class="muted">No expenditures reported.</li>
			{/each}
		</ol>
	</section>
</div>

<div class="tabs" role="tablist">
	{#if reportsReceipts}
		<button role="tab" aria-selected={tab === 'contributions'} onclick={() => (tab = 'contributions')}>Contributions ({g.contributions.length.toLocaleString()})</button>
	{/if}
	<button role="tab" aria-selected={tab === 'expenditures'} onclick={() => (tab = 'expenditures')}>Expenditures ({g.expenditures.length.toLocaleString()})</button>
	<button role="tab" aria-selected={tab === 'ie'} onclick={() => (tab = 'ie')}>IE reports ({g.ie_reports.length.toLocaleString()})</button>
</div>
<section class="card body">
	{#if tab === 'contributions'}
		<ItemTable rows={g.contributions} columns={contribCols} filename="{slug}-contributions.csv" placeholder="Filter contributions…" />
	{:else if tab === 'expenditures'}
		<ItemTable rows={g.expenditures} columns={expendCols} filename="{slug}-expenditures.csv" placeholder="Filter expenditures…" />
	{:else}
		<ItemTable rows={g.ie_reports} columns={ieCols} filename="{slug}-ie-reports.csv" placeholder="Filter IE reports…" />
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
	.small {
		font-size: 12.5px;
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
		overflow-x: auto;
	}
	h2 {
		font-size: 15px;
		margin: 0 0 8px;
	}
	.who {
		font-weight: 600;
	}
	.pos {
		font-size: 12.5px;
		font-weight: 600;
		padding: 2px 8px;
		border-radius: 999px;
		border: 1px solid var(--border);
		white-space: nowrap;
	}
	.c-bar {
		width: 36%;
		min-width: 180px;
	}
	.bar-cell {
		display: flex;
		align-items: center;
		gap: 10px;
	}
	.bar {
		flex: 1;
		height: 8px;
		background: var(--surface-2);
		border-radius: 4px;
		overflow: hidden;
	}
	.bar span {
		display: block;
		height: 100%;
		border-radius: 0 4px 4px 0;
		background: #2a78d6;
	}
	@media (prefers-color-scheme: dark) {
		.bar span {
			background: #3987e5;
		}
	}
	.num {
		font-variant-numeric: tabular-nums;
		white-space: nowrap;
		text-align: right;
		min-width: 88px;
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
	.tabs {
		display: flex;
		gap: 4px;
		margin-top: 20px;
		flex-wrap: wrap;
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
	.more {
		display: flex;
		justify-content: center;
		margin-top: 10px;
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
