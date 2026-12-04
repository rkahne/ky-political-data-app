<script lang="ts">
	import type { Candidate, Level, Results, Unit } from '#lib/api.ts';
	import { fmtInt, fmtPct, titleCase } from '#lib/format.ts';

	let { results, level }: { results: Results; level: Level } = $props();

	const PAGE = 100;
	let query = $state('');
	let limit = $state(PAGE);
	// sort key: 'name' | 'total' | 'margin' | candidate name
	let sortKey = $state<string>('name');
	let sortDesc = $state(false);

	type Row = { name: string; unit: Unit };
	const cands: Candidate[] = $derived(results.candidates);
	const rows: Row[] = $derived(
		level === 'county'
			? results.counties.map((u) => ({ name: titleCase(u.county), unit: u }))
			: results.precincts.map((u) => ({ name: `${titleCase(u.county)} · ${u.precinct}`, unit: u }))
	);
	const filtered = $derived.by(() => {
		const q = query.toLowerCase().trim();
		const out = q ? rows.filter((r) => r.name.toLowerCase().includes(q)) : [...rows];
		const val = (r: Row): number | string =>
			sortKey === 'name' ? r.name : sortKey === 'total' ? r.unit.total : sortKey === 'margin' ? (r.unit.share ?? 0) : share(r.unit, sortKey);
		out.sort((a, b) => {
			const [x, y] = [val(a), val(b)];
			const c = typeof x === 'string' ? x.localeCompare(y as string) : x - (y as number);
			return sortDesc ? -c : c;
		});
		return out;
	});

	$effect(() => {
		// reset paging when the data or filter changes
		void results;
		void query;
		void level;
		limit = PAGE;
	});

	const share = (u: Unit, cand: string) => (u.total ? (u.votes[cand] ?? 0) / u.total : 0);

	function sortBy(key: string) {
		if (sortKey === key) sortDesc = !sortDesc;
		else {
			sortKey = key;
			sortDesc = key !== 'name';
		}
	}

	const arrow = (key: string) => (sortKey === key ? (sortDesc ? ' ↓' : ' ↑') : '');

	function downloadCsv() {
		const esc = (s: string) => (/[",\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s);
		const head = [level === 'county' ? 'county' : 'county,precinct', ...cands.map((c) => esc(c.candidate)), 'total', 'winner'];
		const lines = filtered.map((r) => {
			const u = r.unit as Unit & { county: string; precinct?: string };
			const id = level === 'county' ? esc(u.county) : `${esc(u.county)},${u.precinct}`;
			return [id, ...cands.map((c) => u.votes[c.candidate] ?? 0), u.total, esc(u.winner ?? '')].join(',');
		});
		const blob = new Blob([[head.join(','), ...lines].join('\n')], { type: 'text/csv' });
		const a = document.createElement('a');
		a.href = URL.createObjectURL(blob);
		a.download = `${results.year}-${results.election}-${results.race}${results.party ? '-' + results.party : ''}-${level}.csv`
			.replace(/[^\w.-]+/g, '_')
			.toLowerCase();
		a.click();
		URL.revokeObjectURL(a.href);
	}
</script>

<div class="toolbar">
	<input class="control filter" placeholder={`Filter ${level === 'county' ? 'counties' : 'precincts'}…`} bind:value={query} />
	<span class="count">{filtered.length.toLocaleString()} {level === 'county' ? 'counties' : 'precincts'}</span>
	<button class="btn" onclick={downloadCsv}>Download CSV</button>
</div>

<div class="scroll">
	<table>
		<thead>
			<tr>
				<th class="sticky"><button onclick={() => sortBy('name')}>{level === 'county' ? 'County' : 'Precinct'}{arrow('name')}</button></th>
				{#each cands as c (c.candidate)}
					<th class="num" title={c.candidate}><button onclick={() => sortBy(c.candidate)}>{titleCase(c.candidate)}{arrow(c.candidate)}</button></th>
				{/each}
				<th class="num"><button onclick={() => sortBy('total')}>Total{arrow('total')}</button></th>
				<th><button onclick={() => sortBy('margin')}>Winner{arrow('margin')}</button></th>
			</tr>
		</thead>
		<tbody>
			{#each filtered.slice(0, limit) as r (r.unit.id)}
				<tr>
					<td class="sticky">{r.name}</td>
					{#each cands as c (c.candidate)}
						{@const v = r.unit.votes[c.candidate] ?? 0}
						<td class="num" class:lead={c.candidate === r.unit.winner}>
							{fmtInt(v)} <span class="pct">{fmtPct(r.unit.total ? v / r.unit.total : null)}</span>
						</td>
					{/each}
					<td class="num">{fmtInt(r.unit.total)}</td>
					<td>
						{#if r.unit.winner}
							<span class="winner"><span class="dot" style:background={r.unit.fill}></span>{r.unit.winner === 'Tie' ? 'Tie' : titleCase(r.unit.winner)}</span>
						{/if}
					</td>
				</tr>
			{/each}
		</tbody>
	</table>
</div>
{#if filtered.length > limit}
	<div class="more">
		<button class="btn" onclick={() => (limit += PAGE * 5)}>Show more ({(filtered.length - limit).toLocaleString()} remaining)</button>
	</div>
{/if}

<style>
	.toolbar {
		display: flex;
		gap: 10px;
		align-items: center;
		margin-bottom: 10px;
		flex-wrap: wrap;
	}
	.filter {
		max-width: 260px;
		height: 32px;
	}
	.count {
		color: var(--muted);
		font-size: 13px;
		margin-right: auto;
	}
	.scroll {
		overflow-x: auto;
		border: 1px solid var(--border);
		border-radius: 8px;
	}
	table {
		width: 100%;
		border-collapse: collapse;
		font-size: 13.5px;
	}
	th,
	td {
		padding: 7px 10px;
		border-bottom: 1px solid var(--border);
		white-space: nowrap;
	}
	th {
		position: sticky;
		top: 0;
		background: var(--surface-2);
		text-align: left;
		font-weight: 600;
	}
	th.num {
		text-align: right;
	}
	th button {
		all: unset;
		cursor: pointer;
	}
	.sticky {
		position: sticky;
		left: 0;
		background: var(--surface);
		z-index: 1;
	}
	th.sticky {
		background: var(--surface-2);
		z-index: 2;
	}
	tbody tr:hover td {
		background: var(--surface-2);
	}
	td.lead {
		font-weight: 700;
	}
	.pct {
		color: var(--muted);
		font-weight: 400;
		font-size: 12px;
		margin-left: 4px;
	}
	.winner {
		display: inline-flex;
		align-items: center;
		gap: 6px;
	}
	.dot {
		width: 10px;
		height: 10px;
		border-radius: 3px;
		border: 1px solid var(--border);
	}
	.more {
		display: flex;
		justify-content: center;
		margin-top: 10px;
	}
</style>
