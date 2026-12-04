<script lang="ts">
	import { goto } from '$app/navigation';
	import { billSlug, fmtBill, fmtDate } from '#lib/format.ts';

	let { data } = $props();

	let query = $state('');
	const idx = $derived(data.date ? data.dates.indexOf(data.date) : -1); // dates are newest first
	const go = (d: string) => goto(`?date=${d}`, { reset: false });

	const q = $derived(query.toLowerCase().replace(/\b([hs][a-z]{0,2})\s+(\d+)\b/g, '$1$2').trim());
	const shown = $derived(
		data.actions.filter((g) => !q || g.bill_num.includes(q) || (g.title ?? '').toLowerCase().includes(q) || g.actions.some((a) => a.toLowerCase().includes(q)))
	);
	const total = $derived(data.actions.reduce((n, g) => n + g.actions.length, 0));
</script>

<svelte:head><title>Daily actions · {data.current.session} · Kentucky Political Data</title></svelte:head>

{#if !data.date}
	<p class="muted">No actions recorded for this session.</p>
{:else}
	<div class="bar">
		<button class="btn" disabled={idx >= data.dates.length - 1} onclick={() => go(data.dates[idx + 1])} aria-label="Previous day">‹ Earlier</button>
		<select class="control" value={data.date} onchange={(e) => go(e.currentTarget.value)} aria-label="Date">
			{#each data.dates as d (d)}
				<option value={d}>{fmtDate(d, { weekday: 'short', month: 'short', day: 'numeric', year: 'numeric' })}</option>
			{/each}
		</select>
		<button class="btn" disabled={idx <= 0} onclick={() => go(data.dates[idx - 1])} aria-label="Next day">Later ›</button>
		<input class="control filter" type="search" placeholder="Filter this day…" bind:value={query} aria-label="Filter actions" />
	</div>

	<h1 class="page-title">{fmtDate(data.date, { weekday: 'long', month: 'long', day: 'numeric', year: 'numeric' })}</h1>
	<p class="muted sub">{total} actions on {data.actions.length} bills</p>

	<section class="card">
		<ul class="day">
			{#each shown as g (g.bill_num)}
				<li>
					<a class="bill" href="/legislation/{data.year}/bills/{billSlug(g.bill_num)}">{fmtBill(g.bill_num)}</a>
					<div>
						{#if g.title}<div class="title">{g.title}</div>{/if}
						<ul class="acts">
							{#each g.actions as a, i (i)}<li>{a}</li>{/each}
						</ul>
					</div>
				</li>
			{:else}
				<li class="muted">Nothing matches.</li>
			{/each}
		</ul>
	</section>
{/if}

<style>
	.bar {
		display: flex;
		gap: 8px;
		align-items: center;
		flex-wrap: wrap;
		margin-bottom: 16px;
	}
	.bar select {
		width: auto;
	}
	.bar .btn {
		height: 38px;
	}
	.filter {
		max-width: 260px;
		margin-left: auto;
	}
	.sub {
		margin: 0 0 12px;
	}
	.card {
		padding: 4px 16px;
	}
	.day {
		list-style: none;
		margin: 0;
		padding: 0;
	}
	.day > li {
		display: grid;
		grid-template-columns: 84px 1fr;
		gap: 12px;
		padding: 12px 0;
		border-bottom: 1px solid var(--border);
	}
	.day > li:last-child {
		border-bottom: 0;
	}
	.bill {
		font-weight: 700;
		text-decoration: none;
	}
	.title {
		font-weight: 500;
		margin-bottom: 2px;
	}
	.acts {
		margin: 0;
		padding-left: 18px;
		font-size: 14px;
		color: var(--muted);
	}
	@media (max-width: 720px) {
		.filter {
			margin-left: 0;
			max-width: none;
		}
	}
</style>
