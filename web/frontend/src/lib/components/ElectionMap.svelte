<script lang="ts">
	import { onDestroy, onMount } from 'svelte';
	import {
		Map as MapLibre,
		NavigationControl,
		Popup,
		setWorkerUrl,
		type GeoJSONSource,
		type MapLayerMouseEvent,
		type VectorTileSource
	} from 'maplibre-gl';
	import workerUrl from 'maplibre-gl/dist/maplibre-gl-worker.mjs?url';
	import 'maplibre-gl/dist/maplibre-gl.css';
	import { tileUrl, type CountyCollection, type Level, type Results, type Unit } from '#lib/api.ts';
	import { escapeHtml, fmtInt, fmtPct, titleCase } from '#lib/format.ts';

	// MapLibre 6 resolves its worker relative to its own module; once bundled
	// that path is gone, so point it at the worker file Vite emits.
	setWorkerUrl(workerUrl);

	interface Props {
		year: number;
		level: Level;
		results: Results | null;
		counties: CountyCollection | null;
	}
	let { year, level, results, counties }: Props = $props();

	const KY_BOUNDS: [number, number, number, number] = [-89.6, 36.45, -81.9, 39.2];
	const PRECINCT_LAYER = 'precincts'; // layer name inside the MVT tiles

	let container: HTMLDivElement;
	let map: MapLibre | undefined;
	let ready = $state(false);
	let popup: Popup | undefined;
	let hovered: { source: string; id: string } | null = null;

	const countyById = $derived(new Map(results?.counties.map((c) => [c.countyfp ?? '', c]) ?? []));
	const precinctById = $derived(new Map(results?.precincts.map((p) => [p.id, p]) ?? []));

	// Free, keyless vector basemap (OpenFreeMap; OSM data). Carto's raster
	// basemaps used by the Shiny app now require an API key.
	const BASEMAP = {
		light: 'https://tiles.openfreemap.org/styles/positron',
		dark: 'https://tiles.openfreemap.org/styles/dark'
	};

	onMount(() => {
		const dark = matchMedia('(prefers-color-scheme: dark)').matches;
		const line = dark ? '#0f1216' : '#ffffff';
		map = new MapLibre({
			container,
			style: dark ? BASEMAP.dark : BASEMAP.light,
			bounds: KY_BOUNDS,
			fitBoundsOptions: { padding: 20 },
			attributionControl: { compact: true },
			dragRotate: false,
			pitchWithRotate: false
		});
		if (import.meta.env.DEV) (window as unknown as { __kpdMap: MapLibre }).__kpdMap = map; // for browser tests
		map.addControl(new NavigationControl({ showCompass: false }), 'top-right');
		map.touchZoomRotate.disableRotation();

		map.on('load', () => {
			if (!map) return;
			map.addSource('counties', {
				type: 'geojson',
				data: counties ?? { type: 'FeatureCollection', features: [] },
				promoteId: 'countyfp'
			});
			map.addSource('precincts', {
				type: 'vector',
				tiles: [tileUrl(year)],
				minzoom: 3, // phones fit all of Kentucky at ~z4.5
				maxzoom: 13,
				promoteId: { [PRECINCT_LAYER]: 'key' }
			});

			// Results go under the basemap's place labels so town names stay legible.
			const beneathLabels = map.getStyle().layers.find((l) => l.type === 'symbol')?.id;
			const fill = ['coalesce', ['feature-state', 'fill'], 'rgba(0,0,0,0)'] as const;
			const has = ['boolean', ['feature-state', 'has'], false] as const;
			const hover = ['boolean', ['feature-state', 'hover'], false] as const;

			map.addLayer({
				id: 'precinct-fill', type: 'fill', source: 'precincts', 'source-layer': PRECINCT_LAYER,
				layout: { visibility: 'none' },
				paint: { 'fill-color': fill as never, 'fill-opacity': ['case', has, ['case', hover, 0.95, 0.82], 0] as never }
			}, beneathLabels);
			map.addLayer({
				id: 'precinct-line', type: 'line', source: 'precincts', 'source-layer': PRECINCT_LAYER,
				layout: { visibility: 'none' },
				paint: { 'line-color': line, 'line-width': ['interpolate', ['linear'], ['zoom'], 7, 0.2, 12, 1] as never, 'line-opacity': ['case', has, 0.7, 0] as never }
			}, beneathLabels);
			map.addLayer({
				id: 'county-fill', type: 'fill', source: 'counties',
				paint: { 'fill-color': fill as never, 'fill-opacity': ['case', has, ['case', hover, 0.95, 0.82], 0] as never }
			}, beneathLabels);
			map.addLayer({
				id: 'county-line', type: 'line', source: 'counties',
				paint: { 'line-color': dark ? '#5d6573' : '#8a93a0', 'line-width': ['interpolate', ['linear'], ['zoom'], 6, 0.5, 10, 1.5] as never }
			}, beneathLabels);
			map.addLayer({
				id: 'precinct-hover', type: 'line', source: 'precincts', 'source-layer': PRECINCT_LAYER,
				layout: { visibility: 'none' },
				paint: { 'line-color': dark ? '#ffffff' : '#222222', 'line-width': 2, 'line-opacity': ['case', hover, 1, 0] as never }
			});
			map.addLayer({
				id: 'county-hover', type: 'line', source: 'counties',
				paint: { 'line-color': dark ? '#ffffff' : '#222222', 'line-width': 2.5, 'line-opacity': ['case', hover, 1, 0] as never }
			});

			// Start the attribution collapsed; it covers too much of a small map.
			container.querySelector('.maplibregl-ctrl-attrib')?.classList.remove('maplibregl-compact-show');

			popup = new Popup({ closeButton: false, closeOnClick: false, maxWidth: '320px', offset: 12 });
			for (const id of ['county-fill', 'precinct-fill']) {
				map.on('mousemove', id, onHover);
				map.on('click', id, onHover); // touch screens have no hover
				map.on('mouseleave', id, clearHover);
			}
			ready = true;
		});
	});

	onDestroy(() => map?.remove());

	// Swap precinct tiles when the year (and so the boundary vintage) changes.
	$effect(() => {
		const url = tileUrl(year);
		if (ready) (map!.getSource('precincts') as VectorTileSource).setTiles([url]);
	});

	$effect(() => {
		if (ready && counties) (map!.getSource('counties') as GeoJSONSource).setData(counties as never);
	});

	// Paint results onto features via feature-state (no geometry re-download).
	$effect(() => {
		if (!ready || !map) return;
		const m = map;
		const showPrecincts = level === 'precinct';
		m.removeFeatureState({ source: 'counties' });
		m.removeFeatureState({ source: 'precincts', sourceLayer: PRECINCT_LAYER });
		for (const id of ['precinct-fill', 'precinct-line', 'precinct-hover'])
			m.setLayoutProperty(id, 'visibility', showPrecincts ? 'visible' : 'none');
		m.setLayoutProperty('county-fill', 'visibility', showPrecincts ? 'none' : 'visible');
		if (!results) return;
		if (showPrecincts) {
			for (const p of results.precincts)
				m.setFeatureState({ source: 'precincts', sourceLayer: PRECINCT_LAYER, id: p.id }, { fill: p.fill, has: true });
		} else {
			for (const c of results.counties)
				if (c.countyfp) m.setFeatureState({ source: 'counties', id: c.countyfp }, { fill: c.fill, has: true });
		}
	});

	// Zoom to the counties in the current results whenever a new result set arrives.
	$effect(() => {
		if (!ready || !results || !counties) return;
		const fps = new Set(results.counties.map((c) => c.countyfp));
		const b = bbox(counties.features.filter((f) => fps.has(f.properties.countyfp)).map((f) => f.geometry.coordinates));
		if (b) map!.fitBounds(b, { padding: 32, maxZoom: 11, duration: 600 });
	});

	function bbox(coords: unknown[]): [number, number, number, number] | null {
		let [x0, y0, x1, y1] = [Infinity, Infinity, -Infinity, -Infinity];
		const walk = (c: unknown): void => {
			if (Array.isArray(c) && typeof c[0] === 'number') {
				const [x, y] = c as number[];
				x0 = Math.min(x0, x); y0 = Math.min(y0, y); x1 = Math.max(x1, x); y1 = Math.max(y1, y);
			} else if (Array.isArray(c)) c.forEach(walk);
		};
		walk(coords);
		return isFinite(x0) ? [x0, y0, x1, y1] : null;
	}

	function onHover(e: MapLayerMouseEvent) {
		const f = e.features?.[0];
		if (!map || !f || f.id == null) return clearHover();
		const isCounty = f.layer.id === 'county-fill';
		const id = String(f.id);
		const unit: Unit | undefined = isCounty ? countyById.get(id) : precinctById.get(id);
		if (!unit) return clearHover();

		const source = isCounty ? 'counties' : 'precincts';
		if (hovered?.id !== id || hovered.source !== source) {
			clearHoverState();
			hovered = { source, id };
			map.setFeatureState({ source, id, ...(isCounty ? {} : { sourceLayer: PRECINCT_LAYER }) }, { hover: true });
		}
		map.getCanvas().style.cursor = 'pointer';
		popup!.setLngLat(e.lngLat).setHTML(tooltip(unit, isCounty)).addTo(map);
	}

	function clearHoverState() {
		if (!map || !hovered) return;
		const { source, id } = hovered;
		map.setFeatureState({ source, id, ...(source === 'precincts' ? { sourceLayer: PRECINCT_LAYER } : {}) }, { hover: false });
		hovered = null;
	}

	function clearHover() {
		clearHoverState();
		popup?.remove();
		if (map) map.getCanvas().style.cursor = '';
	}

	function tooltip(u: Unit, isCounty: boolean): string {
		const p = u as Unit & { county: string; precinct?: string };
		const title = isCounty ? `${titleCase(p.county)} County` : `${titleCase(p.county)} · ${p.precinct}`;
		const rows = Object.entries(u.votes)
			.sort((a, b) => b[1] - a[1])
			.map(([name, v]) => {
				const win = name === u.winner;
				return `<tr${win ? ' class="win"' : ''}><td>${escapeHtml(titleCase(name))}</td><td class="num">${fmtInt(v)}</td><td class="num">${fmtPct(u.total ? v / u.total : null)}</td></tr>`;
			})
			.join('');
		return `<div class="tip"><strong>${escapeHtml(title)}</strong><table>${rows}</table><div class="tip-total">${fmtInt(u.total)} votes${u.winner === 'Tie' ? ' · tie' : ''}</div></div>`;
	}
</script>

<div class="map" bind:this={container}></div>

<style>
	.map {
		width: 100%;
		height: 100%;
		min-height: 420px;
		border-radius: var(--radius);
		overflow: hidden;
	}
	:global(.tip table) {
		border-collapse: collapse;
		margin-top: 6px;
	}
	:global(.tip td) {
		padding: 1px 0;
	}
	:global(.tip td + td) {
		padding-left: 12px;
	}
	:global(.tip tr.win td) {
		font-weight: 700;
	}
	:global(.tip-total) {
		margin-top: 6px;
		color: var(--muted);
		font-size: 12px;
	}
</style>
