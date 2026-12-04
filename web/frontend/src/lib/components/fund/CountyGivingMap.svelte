<script lang="ts">
	// Kentucky giving by county: sequential blue ramp (one hue, light -> dark),
	// quantile bins, legend, per-county hover. Counties with no giving stay
	// unfilled (outline only) so "none" never looks like "a little".
	import { onDestroy, onMount } from 'svelte';
	import { Map as MapLibre, Popup, setWorkerUrl, type MapLayerMouseEvent, type GeoJSONSource } from 'maplibre-gl';
	import workerUrl from 'maplibre-gl/dist/maplibre-gl-worker.mjs?url';
	import 'maplibre-gl/dist/maplibre-gl.css';
	import { api, type CountyCollection } from '#lib/api.ts';
	import { escapeHtml, fmtMoney, fmtMoneyShort, titleCase } from '#lib/format.ts';

	setWorkerUrl(workerUrl);

	let { counties: giving }: { counties: { county: string; amount: number; contributions: number }[] } = $props();

	// Reference sequential ramp; dark mode steps run the other way so the
	// smallest amounts recede toward the dark surface.
	const RAMP_LIGHT = ['#b7d3f6', '#86b6ef', '#5598e7', '#256abf', '#104281'];
	const RAMP_DARK = ['#184f95', '#256abf', '#3987e5', '#6da7ec', '#9ec5f4'];
	const dark = typeof matchMedia !== 'undefined' && matchMedia('(prefers-color-scheme: dark)').matches;
	const ramp = dark ? RAMP_DARK : RAMP_LIGHT;

	// Quantile breaks (upper bounds of each bin) over counties that gave
	const breaks = $derived.by(() => {
		const v = giving.map((g) => g.amount).filter((a) => a > 0).sort((a, b) => a - b);
		if (!v.length) return [];
		const q = [0.2, 0.4, 0.6, 0.8, 1].map((p) => v[Math.min(v.length - 1, Math.ceil(p * v.length) - 1)]);
		return q.filter((b, i) => i === 0 || b > q[i - 1]);
	});
	const colorFor = (a: number) => ramp[Math.max(0, breaks.findIndex((b) => a <= b)) + (ramp.length - breaks.length)];
	const byName = $derived(new Map(giving.map((g) => [g.county, g])));

	let container: HTMLDivElement;
	let map: MapLibre | undefined;
	let geo = $state<CountyCollection | null>(null);
	let ready = $state(false);

	onMount(async () => {
		geo = await api.counties();
		map = new MapLibre({
			container,
			style: dark ? 'https://tiles.openfreemap.org/styles/dark' : 'https://tiles.openfreemap.org/styles/positron',
			bounds: [-89.6, 36.45, -81.9, 39.2],
			fitBoundsOptions: { padding: 10 },
			attributionControl: { compact: true },
			dragRotate: false,
			scrollZoom: false
		});
		map.on('load', () => {
			if (!map || !geo) return;
			const beneath = map.getStyle().layers.find((l) => l.type === 'symbol')?.id;
			map.addSource('counties', { type: 'geojson', data: geo as never, promoteId: 'county' });
			map.addLayer({
				id: 'fill', type: 'fill', source: 'counties',
				paint: {
					'fill-color': ['coalesce', ['feature-state', 'fill'], 'rgba(0,0,0,0)'] as never,
					'fill-opacity': ['case', ['boolean', ['feature-state', 'hover'], false], 1, 0.85] as never
				}
			}, beneath);
			map.addLayer({
				id: 'line', type: 'line', source: 'counties',
				paint: { 'line-color': dark ? '#171b21' : '#ffffff', 'line-width': 1 }
			}, beneath);
			map.addLayer({
				id: 'outline', type: 'line', source: 'counties',
				paint: { 'line-color': dark ? '#5d6573' : '#8a93a0', 'line-width': 0.5 }
			}, beneath);
			container.querySelector('.maplibregl-ctrl-attrib')?.classList.remove('maplibregl-compact-show');
			const popup = new Popup({ closeButton: false, closeOnClick: false, offset: 10 });
			let hovered: string | null = null;
			const leave = () => {
				if (hovered) map!.setFeatureState({ source: 'counties', id: hovered }, { hover: false });
				hovered = null;
				popup.remove();
			};
			const move = (e: MapLayerMouseEvent) => {
				const id = e.features?.[0]?.id as string | undefined;
				if (!id) return leave();
				if (hovered !== id) {
					leave();
					hovered = id;
					map!.setFeatureState({ source: 'counties', id }, { hover: true });
				}
				const g = byName.get(id);
				popup.setLngLat(e.lngLat).setHTML(
					`<strong>${escapeHtml(titleCase(id))} County</strong><br>` +
						(g ? `<strong>${fmtMoney(g.amount)}</strong> from ${g.contributions} contribution${g.contributions > 1 ? 's' : ''}` : 'No contributions')
				).addTo(map!);
			};
			map.on('mousemove', 'fill', move);
			map.on('click', 'fill', move);
			map.on('mouseleave', 'fill', leave);
			ready = true;
		});
	});
	onDestroy(() => map?.remove());

	$effect(() => {
		if (!ready || !map) return;
		map.removeFeatureState({ source: 'counties' });
		for (const g of giving) if (g.amount > 0) map.setFeatureState({ source: 'counties', id: g.county }, { fill: colorFor(g.amount) });
	});
</script>

<div class="wrap">
	<div class="map" bind:this={container}></div>
	{#if breaks.length}
		<div class="legend" aria-label="Legend">
			{#each breaks as b, i (i)}
				<span><i style:background={ramp[i + ramp.length - breaks.length]}></i>{i === 0 ? '≤ ' : ''}{fmtMoneyShort(b)}</span>
			{/each}
			<span><i class="none"></i>None</span>
		</div>
	{/if}
</div>

<style>
	.map {
		height: 300px;
		border-radius: 8px;
		overflow: hidden;
	}
	.legend {
		display: flex;
		flex-wrap: wrap;
		gap: 4px 12px;
		margin-top: 8px;
		font-size: 12px;
		color: var(--muted);
		font-variant-numeric: tabular-nums;
	}
	.legend span {
		display: inline-flex;
		align-items: center;
		gap: 5px;
	}
	.legend i {
		width: 14px;
		height: 10px;
		border-radius: 2px;
	}
	.legend i.none {
		border: 1px solid var(--muted);
	}
</style>
