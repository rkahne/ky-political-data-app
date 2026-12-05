<script lang="ts">
	// Small GeoJSON map: fills each feature from `fills[id]`, hover/tap tooltip
	// from `tooltip(id)`, zooms to the data whenever it changes.
	import { onDestroy, onMount } from 'svelte';
	import { Map as MapLibre, NavigationControl, Popup, setWorkerUrl, type GeoJSONSource, type MapLayerMouseEvent } from 'maplibre-gl';
	import workerUrl from 'maplibre-gl/dist/maplibre-gl-worker.mjs?url';
	import 'maplibre-gl/dist/maplibre-gl.css';

	setWorkerUrl(workerUrl);

	interface Props {
		data: { type: 'FeatureCollection'; features: { id?: string | number; properties: Record<string, unknown>; geometry: unknown }[] } | null;
		fills: Record<string, string>;
		tooltip: (id: string) => string | null;
		height?: string;
	}
	let { data, fills, tooltip, height = '460px' }: Props = $props();

	let container: HTMLDivElement;
	let map: MapLibre | undefined;
	let ready = $state(false);
	const dark = typeof matchMedia !== 'undefined' && matchMedia('(prefers-color-scheme: dark)').matches;

	// MapLibre needs numeric ids or a promoted property; copy the id into `fid`
	const withIds = $derived(
		data && {
			...data,
			features: data.features.map((f) => ({ ...f, properties: { ...f.properties, fid: String(f.id) } }))
		}
	);

	onMount(() => {
		map = new MapLibre({
			container,
			style: dark ? 'https://tiles.openfreemap.org/styles/dark' : 'https://tiles.openfreemap.org/styles/positron',
			center: [-85.68, 38.2],
			zoom: 9.5,
			attributionControl: { compact: true },
			dragRotate: false
		});
		map.addControl(new NavigationControl({ showCompass: false }), 'top-right');
		map.on('load', () => {
			if (!map) return;
			const beneath = map.getStyle().layers.find((l) => l.type === 'symbol')?.id;
			map.addSource('shapes', { type: 'geojson', data: { type: 'FeatureCollection', features: [] }, promoteId: 'fid' });
			const hover = ['boolean', ['feature-state', 'hover'], false] as const;
			map.addLayer({
				id: 'fill', type: 'fill', source: 'shapes',
				paint: {
					'fill-color': ['coalesce', ['feature-state', 'fill'], dark ? '#2b313a' : '#e3e6eb'] as never,
					'fill-opacity': ['case', hover, 0.95, 0.8] as never
				}
			}, beneath);
			map.addLayer({ id: 'line', type: 'line', source: 'shapes', paint: { 'line-color': dark ? '#0f1216' : '#ffffff', 'line-width': 1 } }, beneath);
			map.addLayer({ id: 'hover', type: 'line', source: 'shapes', paint: { 'line-color': dark ? '#ffffff' : '#222222', 'line-width': 2, 'line-opacity': ['case', hover, 1, 0] as never } });
			container.querySelector('.maplibregl-ctrl-attrib')?.classList.remove('maplibregl-compact-show');

			const popup = new Popup({ closeButton: false, closeOnClick: false, offset: 10, maxWidth: '300px' });
			let hovered: string | null = null;
			const leave = () => {
				if (hovered) map!.setFeatureState({ source: 'shapes', id: hovered }, { hover: false });
				hovered = null;
				popup.remove();
				map!.getCanvas().style.cursor = '';
			};
			const move = (e: MapLayerMouseEvent) => {
				const id = e.features?.[0]?.id as string | undefined;
				const html = id ? tooltip(id) : null;
				if (!id || !html) return leave();
				if (hovered !== id) {
					leave();
					hovered = id;
					map!.setFeatureState({ source: 'shapes', id }, { hover: true });
				}
				map!.getCanvas().style.cursor = 'pointer';
				popup.setLngLat(e.lngLat).setHTML(html).addTo(map!);
			};
			map.on('mousemove', 'fill', move);
			map.on('click', 'fill', move);
			map.on('mouseleave', 'fill', leave);
			ready = true;
		});
	});
	onDestroy(() => map?.remove());

	// New shapes: replace the source and zoom to them
	$effect(() => {
		if (!ready || !map || !withIds) return;
		(map.getSource('shapes') as GeoJSONSource).setData(withIds as never);
		let [x0, y0, x1, y1] = [Infinity, Infinity, -Infinity, -Infinity];
		const walk = (c: unknown): void => {
			if (Array.isArray(c) && typeof c[0] === 'number') {
				x0 = Math.min(x0, c[0]); y0 = Math.min(y0, c[1]); x1 = Math.max(x1, c[0]); y1 = Math.max(y1, c[1]);
			} else if (Array.isArray(c)) c.forEach(walk);
		};
		for (const f of withIds.features) walk((f.geometry as { coordinates: unknown }).coordinates);
		if (isFinite(x0)) map.fitBounds([x0, y0, x1, y1], { padding: 30, duration: 500, maxZoom: 14 });
	});

	// Colors: feature-state, so recoloring never re-sends geometry
	$effect(() => {
		if (!ready || !map || !withIds) return;
		const m = map;
		m.removeFeatureState({ source: 'shapes' });
		for (const [id, color] of Object.entries(fills)) m.setFeatureState({ source: 'shapes', id }, { fill: color });
	});
</script>

<div class="geomap" bind:this={container} style:height></div>

<style>
	.geomap {
		width: 100%;
		border-radius: 8px;
		overflow: hidden;
	}
</style>
