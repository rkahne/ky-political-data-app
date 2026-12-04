<script lang="ts">
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import type { BillSummary } from '#lib/legislation.ts';
	import { billSlug, fmtBill } from '#lib/format.ts';
	import SponsorList from '#lib/components/leg/SponsorList.svelte';
	import BillStatus from '#lib/components/leg/BillStatus.svelte';

	let { data } = $props();

	type Status = 'all' | 'passed' | 'passed_house' | 'passed_senate' | 'pending' | 'vetoed';
	type PartyFilter = 'any' | 'dem' | 'rep' | 'bipartisan';
	type Chamber = 'all' | 'House' | 'Senate';
	type Kind = 'all' | 'bill' | 'resolution';

	const p = page.url.searchParams;
	let query = $state(p.get('q') ?? '');
	let chamber = $state<Chamber>((p.get('chamber') as Chamber) ?? 'all');
	let kind = $state<Kind>((p.get('type') as Kind) ?? 'bill');
	let status = $state<Status>((p.get('status') as Status) ?? 'all');
	let party = $state<PartyFilter>((p.get('party') as PartyFilter) ?? 'any');
	let limit = $state(50);
	let expanded = $state<string | null>(null);

	const chambers: [Chamber, string][] = [
		['all', 'Both'],
		['House', 'House'],
		['Senate', 'Senate']
	];

	const matchesStatus = (b: BillSummary) =>
		status === 'all' ||
		(status === 'passed' && b.passed) ||
		(status === 'passed_house' && b.passed_house) ||
		(status === 'passed_senate' && b.passed_senate) ||
		(status === 'pending' && !b.passed) ||
		(status === 'vetoed' && b.veto);

	const matchesParty = (b: BillSummary) =>
		party === 'any' ||
		(party === 'dem' && b.dem > 0) ||
		(party === 'rep' && b.rep > 0) ||
		(party === 'bipartisan' && b.dem > 0 && b.rep > 0);

	// Lowercased search text per bill, built once per session
	const haystack = $derived(
		new Map(
			data.bills.map((b) => [
				b.bill_num,
				[b.bill_num, b.title, b.summary ?? '', ...b.sponsors.map((s) => s.name ?? '')].join(' ').toLowerCase()
			])
		)
	);

	const filtered = $derived.by(() => {
		// "HB 15" and "hb15" both match bill hb15
		const terms = query
			.toLowerCase()
			.replace(/\b([hs][a-z]{0,2})\s+(\d+)\b/g, '$1$2')
			.split(/\s+/)
			.filter(Boolean);
		return data.bills.filter(
			(b) =>
				(chamber === 'all' || b.chamber === chamber) &&
				(kind === 'all' || b.type === kind) &&
				matchesStatus(b) &&
				matchesParty(b) &&
				terms.every((t) => haystack.get(b.bill_num)!.includes(t))
		);
	});

	// Keep filters in the URL (shareable) and reset paging when they change
	$effect(() => {
		const q = new URLSearchParams();
		if (query) q.set('q', query);
		if (chamber !== 'all') q.set('chamber', chamber);
		if (kind !== 'bill') q.set('type', kind);
		if (status !== 'all') q.set('status', status);
		if (party !== 'any') q.set('party', party);
		const search = q.size ? `?${q}` : '';
		if (search !== page.url.search)
			goto(`${page.url.pathname}${search}`, { state: {}, shallow: true, replace: true });
		limit = 50;
	});

	const counts = $derived({
		total: data.bills.filter((b) => b.type === 'bill').length,
		passed: data.bills.filter((b) => b.type === 'bill' && b.passed).length
	});
</script>

<svelte:head><title>{data.current.session} bills · Kentucky Political Data</title></svelte:head>

<div class="intro">
	<h1 class="page-title">{data.current.session}</h1>
	<p class="muted">{counts.total.toLocaleString()} bills filed · {counts.passed.toLocaleString()} passed both chambers</p>
</div>

<section class="card">
	<div class="filters">
		<input class="control search" type="search" placeholder="Search bill number, title, summary or sponsor…" bind:value={query} aria-label="Search bills" />
		<div class="segmented" role="group" aria-label="Chamber">
			{#each chambers as [v, l] (v)}
				<button aria-pressed={chamber === v} onclick={() => (chamber = v)}>{l}</button>
			{/each}
		</div>
		<select class="control" bind:value={kind} aria-label="Type">
			<option value="bill">Bills</option>
			<option value="resolution">Resolutions</option>
			<option value="all">Bills &amp; resolutions</option>
		</select>
		<select class="control" bind:value={status} aria-label="Status">
			<option value="all">Any status</option>
			<option value="passed">Passed both chambers</option>
			<option value="passed_house">Passed House</option>
			<option value="passed_senate">Passed Senate</option>
			<option value="pending">Not passed</option>
			<option value="vetoed">Vetoed</option>
		</select>
		<select class="control" bind:value={party} aria-label="Sponsor party">
			<option value="any">Any sponsor</option>
			<option value="dem">Democratic sponsor</option>
			<option value="rep">Republican sponsor</option>
			<option value="bipartisan">Bipartisan sponsors</option>
		</select>
	</div>
	<p class="count muted">{filtered.length.toLocaleString()} of {data.bills.length.toLocaleString()}</p>

	<div class="scroll">
		<table class="list-table">
			<thead>
				<tr>
					<th class="c-bill">Bill</th>
					<th>Title &amp; last action</th>
					<th class="c-spon">Sponsors</th>
					<th class="c-status">Status</th>
				</tr>
			</thead>
			<tbody>
				{#each filtered.slice(0, limit) as b (b.bill_num)}
					<tr>
						<td class="c-bill"><a class="bill" href="/legislation/{data.year}/bills/{billSlug(b.bill_num)}">{fmtBill(b.bill_num)}</a></td>
						<td>
							<div class="title">{b.title}</div>
							{#if b.last_action}<div class="muted small">{b.last_action}</div>{/if}
							{#if b.summary}
								<button
									class="link small"
									onclick={() => (expanded = expanded === b.bill_num ? null : b.bill_num)}
									aria-expanded={expanded === b.bill_num}
								>
									{expanded === b.bill_num ? 'Hide summary' : 'Summary'}
								</button>
								{#if expanded === b.bill_num}<p class="summary">{b.summary}</p>{/if}
							{/if}
						</td>
						<td class="c-spon"><SponsorList sponsors={b.sponsors} year={data.year} max={4} /></td>
						<td class="c-status"><BillStatus {...b} origin={b.chamber} /></td>
					</tr>
				{:else}
					<tr><td colspan="4" class="muted empty">No bills match these filters.</td></tr>
				{/each}
			</tbody>
		</table>
	</div>
	{#if filtered.length > limit}
		<div class="more">
			<button class="btn" onclick={() => (limit += 200)}>Show more ({(filtered.length - limit).toLocaleString()} remaining)</button>
		</div>
	{/if}
</section>

<style>
	.intro {
		margin-bottom: 14px;
	}
	.intro p {
		margin: 0;
	}
	.card {
		padding: 16px;
	}
	.filters {
		display: grid;
		grid-template-columns: minmax(240px, 2fr) auto repeat(3, minmax(140px, 1fr));
		gap: 10px;
		align-items: center;
	}
	.count {
		margin: 10px 0;
		font-size: 13px;
	}
	.scroll {
		overflow-x: auto;
		border: 1px solid var(--border);
		border-radius: 8px;
	}
	.c-bill {
		width: 84px;
		white-space: nowrap;
	}
	.bill {
		font-weight: 700;
		text-decoration: none;
	}
	.title {
		font-weight: 500;
	}
	.small {
		font-size: 12.5px;
	}
	.c-spon {
		width: 28%;
		min-width: 200px;
		font-size: 13px;
	}
	.c-status {
		width: 170px;
	}
	.link {
		all: unset;
		color: var(--accent);
		cursor: pointer;
		margin-top: 4px;
		display: inline-block;
	}
	.link:hover {
		text-decoration: underline;
	}
	.summary {
		margin: 6px 0 0;
		font-size: 13.5px;
		max-width: 70ch;
	}
	.empty {
		text-align: center;
		padding: 30px;
	}
	.more {
		display: flex;
		justify-content: center;
		margin-top: 12px;
	}
	@media (max-width: 1000px) {
		.filters {
			grid-template-columns: 1fr 1fr;
		}
		.search {
			grid-column: 1 / -1;
		}
	}
	@media (max-width: 720px) {
		.c-spon {
			display: none;
		}
	}
</style>
