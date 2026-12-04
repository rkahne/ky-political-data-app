<script lang="ts">
	// Cumulative raised vs. spent over time. Two series on ONE money axis,
	// 2px lines, direct labels at the line ends plus a legend, and a crosshair
	// tooltip that reads out both series at the hovered date.
	import { fmtDate, fmtMoney, fmtMoneyShort } from '#lib/format.ts';

	let { points }: { points: { date: string; raised: number; spent: number }[] } = $props();

	const SERIES = [
		{ key: 'raised', label: 'Raised', color: 'var(--series-1)' },
		{ key: 'spent', label: 'Spent', color: 'var(--series-2)' }
	] as const;

	let width = $state(600);
	const height = 260;
	const m = { top: 12, right: 84, bottom: 26, left: 56 };
	const iw = $derived(Math.max(width - m.left - m.right, 50));
	const ih = height - m.top - m.bottom;

	const toTime = (iso: string) => new Date(iso + 'T00:00:00').getTime();
	const t0 = $derived(points.length ? toTime(points[0].date) : 0);
	const t1 = $derived(points.length ? toTime(points[points.length - 1].date) : 1);
	const yMax = $derived(niceMax(Math.max(1, ...points.map((p) => Math.max(p.raised, p.spent)))));

	const x = (iso: string) => (t1 === t0 ? iw / 2 : ((toTime(iso) - t0) / (t1 - t0)) * iw);
	const y = (v: number) => ih - (v / yMax) * ih;

	function niceMax(v: number) {
		const p = 10 ** Math.floor(Math.log10(v));
		return [1, 2, 2.5, 5, 10].map((s) => s * p).find((s) => s >= v) ?? v;
	}
	const yTicks = $derived([0, 0.25, 0.5, 0.75, 1].map((f) => f * yMax));
	// Evenly spaced in time (not by data index, which bunches up where activity
	// is dense), and only as many as fit: ~1 label per 90px.
	const xTicks = $derived.by(() => {
		if (points.length < 2 || t1 === t0) return points.slice(0, 1).map((p) => p.date);
		const n = Math.max(2, Math.min(5, Math.floor(iw / 90)));
		return Array.from({ length: n }, (_, i) => new Date(t0 + (i * (t1 - t0)) / (n - 1)).toISOString().slice(0, 10));
	});

	// Step-after path: totals only change on days with activity
	const path = (key: 'raised' | 'spent') =>
		points.map((p, i) => `${i ? `H${x(p.date)}V` : `M${x(p.date)},`}${y(p[key])}`).join('');

	let hover = $state<number | null>(null);
	function onMove(e: PointerEvent) {
		const rect = (e.currentTarget as SVGElement).getBoundingClientRect();
		const px = e.clientX - rect.left - m.left;
		let best = 0;
		for (let i = 0; i < points.length; i++) if (Math.abs(x(points[i].date) - px) < Math.abs(x(points[best].date) - px)) best = i;
		hover = points.length ? best : null;
	}
	const last = $derived(points[points.length - 1]);
	// Keep end labels from colliding when the two totals are close
	const endY = $derived.by(() => {
		if (!last) return { raised: 0, spent: 0 };
		let r = y(last.raised), s = y(last.spent);
		if (Math.abs(r - s) < 16) {
			const mid = (r + s) / 2;
			[r, s] = r <= s ? [mid - 8, mid + 8] : [mid + 8, mid - 8];
		}
		return { raised: r, spent: s };
	});
</script>

<div class="burn" bind:clientWidth={width}>
	<div class="legend" aria-hidden="true">
		{#each SERIES as s (s.key)}<span><i style:background={s.color}></i>{s.label}</span>{/each}
	</div>
	{#if points.length}
		<svg {width} {height} role="img" aria-label="Cumulative money raised and spent over time">
			<g transform="translate({m.left},{m.top})">
				{#each yTicks as t (t)}
					<line class="grid" x1="0" x2={iw} y1={y(t)} y2={y(t)} />
					<text class="tick" x="-8" y={y(t)} dy="0.32em" text-anchor="end">{fmtMoneyShort(t)}</text>
				{/each}
				{#each xTicks as d, i (i)}
					<text class="tick" x={x(d)} y={ih + 18} text-anchor={i === 0 ? 'start' : i === xTicks.length - 1 ? 'end' : 'middle'}>
						{fmtDate(d, { month: 'short', day: 'numeric' })}
					</text>
				{/each}
				{#each SERIES as s (s.key)}
					<path d={path(s.key)} fill="none" stroke={s.color} stroke-width="2" stroke-linejoin="round" stroke-linecap="round" />
				{/each}
				{#if last}
					{#each SERIES as s (s.key)}
						<circle cx={x(last.date)} cy={y(last[s.key])} r="4" fill={s.color} stroke="var(--surface)" stroke-width="2" />
						<text class="end" x={iw + 8} y={endY[s.key]} dy="0.32em">{s.label} {fmtMoneyShort(last[s.key])}</text>
					{/each}
				{/if}
				{#if hover !== null}
					{@const p = points[hover]}
					<line class="cross" x1={x(p.date)} x2={x(p.date)} y1="0" y2={ih} />
					{#each SERIES as s (s.key)}
						<circle cx={x(p.date)} cy={y(p[s.key])} r="4" fill={s.color} stroke="var(--surface)" stroke-width="2" />
					{/each}
				{/if}
				<rect
					class="hit"
					width={iw}
					height={ih}
					role="presentation"
					onpointermove={onMove}
					onpointerleave={() => (hover = null)}
				/>
			</g>
		</svg>
		{#if hover !== null}
			{@const p = points[hover]}
			{@const left = Math.min(Math.max(m.left + x(p.date) + 12, 0), width - 170)}
			<div class="tip" style:left="{left}px" style:top="{m.top}px">
				<div class="tip-date">{fmtDate(p.date)}</div>
				{#each SERIES as s (s.key)}
					<div class="tip-row"><i style:background={s.color}></i><strong>{fmtMoney(p[s.key])}</strong> {s.label.toLowerCase()}</div>
				{/each}
				<div class="tip-row muted">{fmtMoney(p.raised - p.spent)} on hand</div>
			</div>
		{/if}
	{:else}
		<p class="muted">No dated activity.</p>
	{/if}
</div>

<style>
	.burn {
		position: relative;
		--series-1: #2a78d6;
		--series-2: #eb6834;
	}
	@media (prefers-color-scheme: dark) {
		.burn {
			--series-1: #3987e5;
			--series-2: #d95926;
		}
	}
	.legend {
		display: flex;
		gap: 16px;
		font-size: 12.5px;
		color: var(--muted);
		margin-bottom: 4px;
	}
	.legend span {
		display: inline-flex;
		align-items: center;
		gap: 6px;
	}
	.legend i {
		width: 14px;
		height: 2px;
		border-radius: 1px;
	}
	svg {
		display: block;
		overflow: visible;
	}
	.grid {
		stroke: var(--border);
		stroke-width: 1;
	}
	.tick {
		fill: var(--muted);
		font-size: 11px;
		font-variant-numeric: tabular-nums;
	}
	.end {
		fill: var(--text);
		font-size: 12px;
		font-weight: 600;
	}
	.cross {
		stroke: var(--muted);
		stroke-width: 1;
	}
	.hit {
		fill: transparent;
		cursor: crosshair;
	}
	.tip {
		position: absolute;
		pointer-events: none;
		background: var(--surface);
		border: 1px solid var(--border);
		border-radius: 8px;
		box-shadow: var(--shadow);
		padding: 8px 10px;
		font-size: 12.5px;
		min-width: 150px;
	}
	.tip-date {
		color: var(--muted);
		margin-bottom: 4px;
	}
	.tip-row {
		display: flex;
		align-items: center;
		gap: 6px;
		font-variant-numeric: tabular-nums;
	}
	.tip-row i {
		width: 10px;
		height: 2px;
	}
</style>
