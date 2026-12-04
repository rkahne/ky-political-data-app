<script lang="ts">
	// Individual donors by how much they gave in total. One series (blue),
	// columns <= 24px with 4px rounded tops, per-column hover tooltip.
	import { fmtMoney } from '#lib/format.ts';

	let { buckets }: { buckets: { min: number; max: number | null; donors: number; amount: number }[] } = $props();

	let width = $state(400);
	const height = 200;
	const m = { top: 18, right: 8, bottom: 28, left: 8 };
	const iw = $derived(Math.max(width - m.left - m.right, 50));
	const ih = height - m.top - m.bottom;
	const maxDonors = $derived(Math.max(1, ...buckets.map((b) => b.donors)));
	const band = $derived(iw / Math.max(buckets.length, 1));
	const bw = $derived(Math.min(24, band * 0.6));
	const label = (b: { min: number; max: number | null }) =>
		b.max === null ? `$${b.min.toLocaleString()}+` : `$${b.min.toLocaleString()}–${(b.max - 1).toLocaleString()}`;
	let hover = $state<number | null>(null);

	// Rounded data-end on top, square at the baseline
	function bar(x: number, h: number) {
		const r = Math.min(4, h, bw / 2);
		const y0 = ih, y1 = ih - h;
		return `M${x},${y0}V${y1 + r}Q${x},${y1} ${x + r},${y1}H${x + bw - r}Q${x + bw},${y1} ${x + bw},${y1 + r}V${y0}Z`;
	}
</script>

<div class="hist" bind:clientWidth={width}>
	<svg {width} {height} role="img" aria-label="Number of individual donors by total amount given">
		<g transform="translate({m.left},{m.top})">
			<line class="base" x1="0" x2={iw} y1={ih} y2={ih} />
			{#each buckets as b, i (b.min)}
				{@const h = (b.donors / maxDonors) * ih}
				{@const bx = i * band + (band - bw) / 2}
				<!-- hit target is the whole band, bigger than the mark -->
				<rect
					class="hit"
					x={i * band}
					y="0"
					width={band}
					height={ih}
					role="presentation"
					onpointerenter={() => (hover = i)}
					onpointerleave={() => (hover = null)}
				/>
				{#if b.donors > 0}
					<path d={bar(bx, Math.max(h, 2))} class="col" class:on={hover === i} />
				{/if}
				<text class="val" x={bx + bw / 2} y={ih - h - 6} text-anchor="middle">{b.donors}</text>
				<text class="tick" x={i * band + band / 2} y={ih + 18} text-anchor="middle">{label(b)}</text>
			{/each}
		</g>
	</svg>
	{#if hover !== null}
		{@const b = buckets[hover]}
		<div class="tip" style:left="{Math.min(m.left + hover * band + band / 2 + 10, width - 170)}px">
			<div class="muted">Gave {label(b)} in total</div>
			<div><strong>{b.donors.toLocaleString()}</strong> donors</div>
			<div><strong>{fmtMoney(b.amount)}</strong> combined</div>
		</div>
	{/if}
</div>

<style>
	.hist {
		position: relative;
		--series-1: #2a78d6;
	}
	@media (prefers-color-scheme: dark) {
		.hist {
			--series-1: #3987e5;
		}
	}
	svg {
		display: block;
	}
	.base {
		stroke: var(--border);
	}
	.col {
		fill: var(--series-1);
	}
	.col.on {
		opacity: 0.8;
	}
	.hit {
		fill: transparent;
	}
	.val {
		fill: var(--text);
		font-size: 11.5px;
		font-variant-numeric: tabular-nums;
	}
	.tick {
		fill: var(--muted);
		font-size: 11px;
	}
	.tip {
		position: absolute;
		top: 0;
		pointer-events: none;
		background: var(--surface);
		border: 1px solid var(--border);
		border-radius: 8px;
		box-shadow: var(--shadow);
		padding: 8px 10px;
		font-size: 12.5px;
		min-width: 150px;
	}
</style>
