<script lang="ts">
	// Democratic share by year for up to three series on ONE axis (or the district's
	// gap from each benchmark). Categorical slots 1-3 (validated light + dark);
	// slot 3 is under 3:1 contrast in light mode, so a data table is always shown.
	import { fmtPct } from '#lib/format.ts';

	interface Point {
		year: number;
		district: number | null;
		county: number | null;
		national: number | null;
	}
	let { points, label, mode }: { points: Point[]; label: string; mode: 'share' | 'diff' } = $props();

	type Key = 'district' | 'county' | 'national' | 'vsCounty' | 'vsNational';
	const series = $derived<{ key: Key; label: string; color: string }[]>(
		mode === 'share'
			? [
					{ key: 'district', label, color: 'var(--series-1)' },
					{ key: 'county', label: 'Jefferson County', color: 'var(--series-2)' },
					{ key: 'national', label: 'National', color: 'var(--series-3)' }
				]
			: [
					{ key: 'vsCounty', label: 'vs. Jefferson County', color: 'var(--series-2)' },
					{ key: 'vsNational', label: 'vs. National', color: 'var(--series-3)' }
				]
	);
	const rows = $derived(
		points.map((p) => ({
			...p,
			vsCounty: p.district != null && p.county != null ? p.district - p.county : null,
			vsNational: p.district != null && p.national != null ? p.district - p.national : null
		}))
	);
	const val = (r: (typeof rows)[number], k: Key) => r[k] as number | null;

	let width = $state(600);
	const height = 240;
	const m = { top: 14, right: 150, bottom: 26, left: 48 };
	const iw = $derived(Math.max(width - m.left - m.right, 80));
	const ih = height - m.top - m.bottom;
	const values = $derived(rows.flatMap((r) => series.map((s) => val(r, s.key))).filter((v): v is number => v != null));
	const [lo, hi] = $derived.by(() => {
		if (!values.length) return [0, 1];
		let a = Math.min(...values), b = Math.max(...values);
		if (mode === 'diff') {
			a = Math.min(a, 0);
			b = Math.max(b, 0);
		}
		const pad = Math.max((b - a) * 0.12, 0.02);
		return [a - pad, b + pad];
	});
	const x = (i: number) => (rows.length <= 1 ? iw / 2 : (i / (rows.length - 1)) * iw);
	const y = (v: number) => ih - ((v - lo) / (hi - lo)) * ih;
	const ticks = $derived(Array.from({ length: 5 }, (_, i) => lo + ((hi - lo) * i) / 4));
	const fmt = (v: number) => (mode === 'diff' ? `${v >= 0 ? '+' : ''}${(v * 100).toFixed(1)} pts` : fmtPct(v));

	function path(k: Key) {
		let d = '';
		rows.forEach((r, i) => {
			const v = val(r, k);
			if (v == null) return;
			d += `${d ? 'L' : 'M'}${x(i)},${y(v)}`;
		});
		return d;
	}
	function lastPoint(k: Key) {
		for (let i = rows.length - 1; i >= 0; i--) {
			const v = val(rows[i], k);
			if (v != null) return { i, v };
		}
		return null;
	}
	// End labels, nudged apart when lines finish close together
	const endLabels = $derived.by(() => {
		const out = series.map((s) => ({ ...s, p: lastPoint(s.key) })).filter((s) => s.p) as ((typeof series)[number] & { p: { i: number; v: number } })[];
		const ys = out.map((s) => y(s.p.v)).sort((a, b) => a - b);
		const placed = new Map<number, number>();
		let prev = -Infinity;
		for (const yy of ys) {
			const v = Math.max(yy, prev + 15);
			placed.set(yy, v);
			prev = v;
		}
		return out.map((s) => ({ ...s, ly: placed.get(y(s.p.v)) ?? y(s.p.v) }));
	});

	let hover = $state<number | null>(null);
	function onMove(e: PointerEvent) {
		const r = (e.currentTarget as SVGElement).getBoundingClientRect();
		const px = e.clientX - r.left;
		let best = 0;
		rows.forEach((_, i) => {
			if (Math.abs(x(i) - px) < Math.abs(x(best) - px)) best = i;
		});
		hover = rows.length ? best : null;
	}
</script>

<div class="trend" bind:clientWidth={width}>
	<div class="legend" aria-hidden="true">
		{#each series as s (s.key)}<span><i style:background={s.color}></i>{s.label}</span>{/each}
	</div>
	<svg {width} {height} role="img" aria-label="Democratic vote share by year">
		<g transform="translate({m.left},{m.top})">
			{#each ticks as t (t)}
				<line class="grid" x1="0" x2={iw} y1={y(t)} y2={y(t)} />
				<text class="tick" x="-8" y={y(t)} dy="0.32em" text-anchor="end">{mode === 'diff' ? `${(t * 100).toFixed(0)}` : `${Math.round(t * 100)}%`}</text>
			{/each}
			{#if mode === 'diff'}<line class="zero" x1="0" x2={iw} y1={y(0)} y2={y(0)} />{/if}
			{#each rows as r, i (r.year)}
				<text class="tick" x={x(i)} y={ih + 18} text-anchor="middle">{r.year}</text>
			{/each}
			{#each series as s (s.key)}
				<path d={path(s.key)} fill="none" stroke={s.color} stroke-width="2" stroke-linejoin="round" stroke-linecap="round" />
				{#each rows as r, i (r.year)}
					{@const v = val(r, s.key)}
					{#if v != null}<circle cx={x(i)} cy={y(v)} r="4" fill={s.color} stroke="var(--surface)" stroke-width="2" />{/if}
				{/each}
			{/each}
			{#each endLabels as s (s.key)}
				<text class="end" x={iw + 10} y={s.ly} dy="0.32em">{fmt(s.p.v)} {s.label}</text>
			{/each}
			{#if hover !== null}<line class="cross" x1={x(hover)} x2={x(hover)} y1="0" y2={ih} />{/if}
			<rect class="hit" width={iw} height={ih} role="presentation" onpointermove={onMove} onpointerleave={() => (hover = null)} />
		</g>
	</svg>
	{#if hover !== null}
		{@const r = rows[hover]}
		<div class="tip" style:left="{Math.min(m.left + x(hover) + 12, width - 200)}px">
			<div class="muted">{r.year}</div>
			{#each series as s (s.key)}
				<div class="tr"><i style:background={s.color}></i><strong>{val(r, s.key) == null ? '—' : fmt(val(r, s.key)!)}</strong> {s.label}</div>
			{/each}
		</div>
	{/if}

	<table class="list-table data">
		<thead><tr><th>Year</th><th class="num">{label}</th><th class="num">Jefferson County</th><th class="num">National</th></tr></thead>
		<tbody>
			{#each rows as r (r.year)}
				<tr><td>{r.year}</td><td class="num">{fmtPct(r.district)}</td><td class="num">{fmtPct(r.county)}</td><td class="num">{fmtPct(r.national)}</td></tr>
			{/each}
		</tbody>
	</table>
</div>

<style>
	.trend {
		position: relative;
		--series-1: #2a78d6;
		--series-2: #eb6834;
		--series-3: #1baf7a;
	}
	@media (prefers-color-scheme: dark) {
		.trend {
			--series-1: #3987e5;
			--series-2: #d95926;
			--series-3: #199e70;
		}
	}
	.legend {
		display: flex;
		flex-wrap: wrap;
		gap: 14px;
		font-size: 12.5px;
		color: var(--muted);
		margin-bottom: 4px;
	}
	.legend span {
		display: inline-flex;
		align-items: center;
		gap: 6px;
	}
	.legend i,
	.tr i {
		width: 14px;
		height: 2px;
	}
	svg {
		display: block;
		overflow: visible;
	}
	.grid {
		stroke: var(--border);
	}
	.zero {
		stroke: var(--muted);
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
	}
	.hit {
		fill: transparent;
		cursor: crosshair;
	}
	.tip {
		position: absolute;
		top: 24px;
		pointer-events: none;
		background: var(--surface);
		border: 1px solid var(--border);
		border-radius: 8px;
		box-shadow: var(--shadow);
		padding: 8px 10px;
		font-size: 12.5px;
		min-width: 180px;
	}
	.tr {
		display: flex;
		align-items: center;
		gap: 6px;
		font-variant-numeric: tabular-nums;
	}
	.data {
		margin-top: 10px;
		font-size: 13px;
	}
	.data .num,
	.data th.num {
		text-align: right;
		font-variant-numeric: tabular-nums;
	}
</style>
