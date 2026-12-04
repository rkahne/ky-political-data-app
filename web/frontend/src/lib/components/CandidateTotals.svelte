<script lang="ts">
	import type { Candidate } from '#lib/api.ts';
	import { NEUTRAL, fmtInt, fmtPct, titleCase } from '#lib/format.ts';

	let { candidates }: { candidates: Candidate[] } = $props();
	const total = $derived(candidates.reduce((n, c) => n + c.votes, 0));
	const lead = $derived(candidates[0]?.votes ?? 0);
</script>

<ol class="totals">
	{#each candidates as c, i (c.candidate)}
		<li class:winner={i === 0 && c.votes > (candidates[1]?.votes ?? -1)}>
			<div class="row">
				<span class="swatch" style:background={c.color ?? NEUTRAL}></span>
				<span class="name">{titleCase(c.candidate)}</span>
				<span class="num pct">{fmtPct(c.pct)}</span>
			</div>
			<div class="row sub">
				<div class="bar"><span style:width="{lead ? (100 * c.votes) / lead : 0}%" style:background={c.color ?? NEUTRAL}></span></div>
				<span class="num votes">{fmtInt(c.votes)}</span>
			</div>
		</li>
	{/each}
</ol>
<p class="total">{fmtInt(total)} total votes</p>

<style>
	.totals {
		list-style: none;
		margin: 0;
		padding: 0;
		display: grid;
		gap: 10px;
	}
	.row {
		display: flex;
		align-items: center;
		gap: 8px;
	}
	.swatch {
		width: 10px;
		height: 10px;
		border-radius: 3px;
		flex: none;
	}
	.name {
		flex: 1;
		min-width: 0;
		overflow: hidden;
		text-overflow: ellipsis;
		white-space: nowrap;
	}
	.winner .name,
	.winner .pct {
		font-weight: 700;
	}
	.sub {
		margin-top: 3px;
		padding-left: 18px;
	}
	.bar {
		flex: 1;
		height: 6px;
		background: var(--surface-2);
		border-radius: 3px;
		overflow: hidden;
	}
	.bar span {
		display: block;
		height: 100%;
		border-radius: 3px;
	}
	.votes {
		font-size: 12.5px;
		color: var(--muted);
		min-width: 70px;
	}
	.total {
		margin: 12px 0 0;
		font-size: 12.5px;
		color: var(--muted);
	}
</style>
