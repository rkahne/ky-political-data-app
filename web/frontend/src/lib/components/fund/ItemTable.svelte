<script lang="ts" generics="T extends object">
	import type { Column } from '#lib/fundraising.ts';

	interface Props {
		rows: T[];
		columns: Column<T>[];
		filename: string;
		placeholder?: string;
	}
	let { rows, columns, filename, placeholder = 'Filter…' }: Props = $props();

	const get = (r: T, k: string): unknown => (r as Record<string, unknown>)[k];

	const PAGE = 50;
	let query = $state('');
	let sortKey = $state<string | null>(null);
	let desc = $state(true);
	let limit = $state(PAGE);

	const text = (r: T) => columns.map((c) => String(get(r, c.key) ?? '')).join(' ').toLowerCase();
	const filtered = $derived.by(() => {
		const q = query.toLowerCase().trim();
		const out = q ? rows.filter((r) => text(r).includes(q)) : [...rows];
		if (sortKey) {
			const k = sortKey;
			out.sort((a, b) => {
				const [x, y] = [get(a, k), get(b, k)];
				if (x == null) return 1;
				if (y == null) return -1;
				const c = typeof x === 'number' ? x - (y as number) : String(x).localeCompare(String(y));
				return desc ? -c : c;
			});
		}
		return out;
	});
	const total = $derived(filtered.reduce((n, r) => n + (Number(get(r, 'amount')) || 0), 0));

	$effect(() => {
		void query;
		void rows;
		limit = PAGE;
	});

	function sort(key: string) {
		if (sortKey === key) desc = !desc;
		else {
			sortKey = key;
			desc = true;
		}
	}

	function download() {
		const esc = (v: unknown) => {
			const s = v == null ? '' : String(v);
			return /[",\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s;
		};
		const lines = [columns.map((c) => esc(c.label)).join(','), ...filtered.map((r) => columns.map((c) => esc(get(r, c.key))).join(','))];
		const a = document.createElement('a');
		a.href = URL.createObjectURL(new Blob([lines.join('\n')], { type: 'text/csv' }));
		a.download = filename;
		a.click();
		URL.revokeObjectURL(a.href);
	}
</script>

<div class="toolbar">
	<input class="control" type="search" {placeholder} bind:value={query} aria-label={placeholder} />
	<span class="muted count">
		{filtered.length.toLocaleString()} rows{#if 'amount' in (rows[0] ?? {})}&nbsp;· {total.toLocaleString('en-US', { style: 'currency', currency: 'USD', maximumFractionDigits: 0 })}{/if}
	</span>
	<button class="btn" onclick={download}>Download CSV</button>
</div>
<div class="scroll">
	<table class="list-table">
		<thead>
			<tr>
				{#each columns as c (c.key)}
					<th class:num={c.num}>
						<button onclick={() => sort(c.key)}>{c.label}{sortKey === c.key ? (desc ? ' ↓' : ' ↑') : ''}</button>
					</th>
				{/each}
			</tr>
		</thead>
		<tbody>
			{#each filtered.slice(0, limit) as r, i (i)}
				<tr>
					{#each columns as c (c.key)}
						<td class:num={c.num}>{c.fmt ? c.fmt(get(r, c.key)) : String(get(r, c.key) ?? '')}</td>
					{/each}
				</tr>
			{:else}
				<tr><td colspan={columns.length} class="muted">Nothing to show.</td></tr>
			{/each}
		</tbody>
	</table>
</div>
{#if filtered.length > limit}
	<div class="more"><button class="btn" onclick={() => (limit += PAGE * 4)}>Show more ({(filtered.length - limit).toLocaleString()} remaining)</button></div>
{/if}

<style>
	.toolbar {
		display: flex;
		gap: 10px;
		align-items: center;
		margin-bottom: 10px;
		flex-wrap: wrap;
	}
	.toolbar input {
		max-width: 280px;
		height: 32px;
	}
	.count {
		margin-right: auto;
		font-size: 13px;
	}
	.scroll {
		overflow-x: auto;
		border: 1px solid var(--border);
		border-radius: 8px;
	}
	th button {
		all: unset;
		cursor: pointer;
	}
	th.num,
	td.num {
		text-align: right;
		font-variant-numeric: tabular-nums;
		white-space: nowrap;
	}
	td {
		font-size: 13.5px;
	}
	.more {
		display: flex;
		justify-content: center;
		margin-top: 10px;
	}
</style>
