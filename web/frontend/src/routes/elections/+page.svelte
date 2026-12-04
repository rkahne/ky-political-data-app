<script lang="ts">
	import { onDestroy, onMount } from 'svelte';
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import {
		api,
		type CountyCollection,
		type Election,
		type Level,
		type RaceGroup,
		type RaceOption,
		type Results,
		type YearInfo
	} from '#lib/api.ts';
	import ElectionMap from '#lib/components/ElectionMap.svelte';
	import RacePicker from '#lib/components/RacePicker.svelte';
	import CountyPicker from '#lib/components/CountyPicker.svelte';
	import CandidateTotals from '#lib/components/CandidateTotals.svelte';
	import ResultsTable from '#lib/components/ResultsTable.svelte';

	let years = $state<YearInfo[]>([]);
	let year = $state<number | null>(null);
	let election = $state<Election>('general');
	let groups = $state<RaceGroup[]>([]);
	let choice = $state<RaceOption | null>(null);
	let level = $state<Level>('precinct');
	let counties = $state<string[]>([]);
	let results = $state<Results | null>(null);
	let countyGeo = $state<CountyCollection | null>(null);
	let loadingRaces = $state(false);
	let loadingResults = $state(false);
	let error = $state<string | null>(null);

	const elections = $derived(years.find((y) => y.year === year)?.elections ?? []);
	// A contest choice ("BOARD OF EDUCATION ... — Fayette County") limits everything
	// to its counties; `counties` is the user's narrower pick within that (empty = all).
	const scope = $derived(choice?.counties ?? results?.all_counties ?? []);
	const effectiveCounties = () => (counties.length ? counties : (choice?.counties ?? []));

	let racesCtl: AbortController | undefined;
	let resultsCtl: AbortController | undefined;
	let destroyed = false;

	// A request finishing after the user has navigated away must not rewrite
	// the next page's URL (syncUrl) or touch this page's state.
	onDestroy(() => {
		destroyed = true;
		racesCtl?.abort();
		resultsCtl?.abort();
	});

	const isAbort = (e: unknown) => e instanceof DOMException && e.name === 'AbortError';
	const message = (e: unknown) => (e instanceof Error ? e.message : String(e));

	onMount(async () => {
		const p = page.url.searchParams;
		api.counties().then((g) => (countyGeo = g)).catch((e) => (error = message(e)));
		try {
			years = await api.years();
		} catch (e) {
			error = `Could not reach the data service (${message(e)})`;
			return;
		}
		const y = Number(p.get('year'));
		year = years.some((x) => x.year === y) ? y : years[0].year;
		election = pickElection(p.get('type'));
		level = p.get('level') === 'county' ? 'county' : 'precinct';
		await loadRaces({ race: p.get('race'), party: p.get('party'), counties: p.get('counties')?.split(',').filter(Boolean) ?? [] });
	});

	function pickElection(want: string | null): Election {
		const avail = years.find((x) => x.year === year)?.elections ?? [];
		if (want && avail.includes(want as Election)) return want as Election;
		return avail.includes('general') ? 'general' : (avail[0] ?? 'general');
	}

	/** Load the picker for year/election, then keep the same race if it exists. */
	async function loadRaces(want?: { race: string | null; party: string | null; counties: string[] }) {
		if (year == null || destroyed) return;
		racesCtl?.abort();
		const ctl = (racesCtl = new AbortController());
		loadingRaces = true;
		error = null;
		try {
			groups = await api.races(year, election, ctl.signal);
		} catch (e) {
			if (!isAbort(e)) error = message(e);
			return;
		} finally {
			if (!ctl.signal.aborted) loadingRaces = false;
		}
		const opts = groups.flatMap((g) => g.options);
		const prefer = want?.race ? want : choice ? { race: choice.race, party: choice.party, counties: effectiveCounties() } : null;
		let next: RaceOption | null = null;
		if (prefer) {
			const same = opts.filter((o) => o.race === prefer.race && o.party === (prefer.party ?? null));
			const sameRace = same.length ? same : opts.filter((o) => o.race === prefer.race);
			// Several county contests share the name: keep the one in the same county
			next = sameRace.find((o) => o.counties?.includes(prefer.counties[0])) ?? sameRace[0] ?? null;
		}
		choice = next ?? opts[0] ?? null;
		// Keep a narrower county pick only if it fits inside the chosen contest
		const wanted = prefer?.counties ?? [];
		const fits = wanted.filter((c) => !choice?.counties || choice.counties.includes(c));
		counties = fits.length && fits.length !== choice?.counties?.length ? fits : [];
		await loadResults();
	}

	async function loadResults() {
		if (destroyed) return;
		if (year == null || !choice) {
			results = null;
			return;
		}
		resultsCtl?.abort();
		const ctl = (resultsCtl = new AbortController());
		loadingResults = true;
		error = null;
		try {
			results = await api.results(year, election, choice.race, choice.party, effectiveCounties(), ctl.signal);
			syncUrl();
		} catch (e) {
			if (!isAbort(e)) error = message(e);
		} finally {
			if (!ctl.signal.aborted) loadingResults = false;
		}
	}

	function syncUrl() {
		if (destroyed) return;
		const q = new URLSearchParams();
		if (year != null) q.set('year', String(year));
		q.set('type', election);
		if (choice) q.set('race', choice.race);
		if (choice?.party) q.set('party', choice.party);
		if (level !== 'precinct') q.set('level', level);
		const eff = effectiveCounties();
		if (eff.length) q.set('counties', eff.join(','));
		goto(`?${q}`, { state: {}, shallow: true, replace: true });
	}

	function setYear(y: number) {
		year = y;
		election = pickElection(election);
		loadRaces();
	}

	function setElection(e: Election) {
		election = e;
		loadRaces();
	}

	function setRace(o: RaceOption) {
		choice = o;
		counties = [];
		loadResults();
	}

	function setCounties(c: string[]) {
		counties = c;
		loadResults();
	}

	function setLevel(l: Level) {
		level = l;
		syncUrl();
	}

	const partyNote: Record<string, string> = {
		__UNLABELED__: 'Candidates in this primary whose party could not be determined.',
		__ALL__: 'Nonpartisan primary — all candidates appear on one ballot.'
	};
</script>

<svelte:head>
	<title>{choice ? `${choice.label} · ${year}` : 'Elections'} · Kentucky Political Data</title>
</svelte:head>

<div class="layout">
	<aside class="card panel">
		<div class="filters">
			<div class="row2">
				<div>
					<label class="label" for="year">Year</label>
					<select id="year" class="control" value={year} onchange={(e) => setYear(Number(e.currentTarget.value))} disabled={!years.length}>
						{#each years as y (y.year)}
							<option value={y.year}>{y.year}</option>
						{/each}
					</select>
				</div>
				<div>
					<span class="label">Election</span>
					<div class="segmented" role="group" aria-label="Election type">
						{#each ['general', 'primary'] as const as e (e)}
							<button aria-pressed={election === e} disabled={!elections.includes(e)} onclick={() => setElection(e)}>
								{e === 'general' ? 'General' : 'Primary'}
							</button>
						{/each}
					</div>
				</div>
			</div>

			<div>
				<span class="label">Race</span>
				<RacePicker {groups} selected={choice} onselect={setRace} disabled={loadingRaces || !groups.length} />
			</div>

			<div class="row2">
				<div>
					<span class="label">Detail</span>
					<div class="segmented" role="group" aria-label="Map detail level">
						<button aria-pressed={level === 'precinct'} onclick={() => setLevel('precinct')}>Precinct</button>
						<button aria-pressed={level === 'county'} onclick={() => setLevel('county')}>County</button>
					</div>
				</div>
				<div>
					<span class="label">Counties</span>
					<CountyPicker options={scope} selected={counties} onchange={setCounties} />
				</div>
			</div>
		</div>

		<div class="totals">
			{#if error}
				<p class="error" role="alert">{error}</p>
			{:else if results}
				<h2>{choice?.label ?? results.race}</h2>
				<p class="meta">
					{results.year} {results.election}{counties.length ? ` · ${counties.length} counties` : ''}
				</p>
				{#if results.party && partyNote[results.party]}
					<p class="note">{partyNote[results.party]}</p>
				{/if}
				<CandidateTotals candidates={results.candidates} />
			{:else}
				<div class="skeleton" aria-hidden="true"></div>
			{/if}
		</div>
	</aside>

	<section class="card map-card" aria-label="Results map">
		{#if year != null}
			<ElectionMap {year} {level} {results} counties={countyGeo} />
		{/if}
		{#if loadingResults || loadingRaces}
			<div class="loading" role="status">Loading…</div>
		{/if}
		<div class="legend">Darker shade = larger winning share (50% → 85%+). Hover or tap for details.</div>
	</section>
</div>

{#if results}
	<section class="card table-card" aria-label="Results table">
		<ResultsTable {results} {level} />
		<p class="disclaimer">
			Results come from a scrape of election-night reporting and may differ slightly from certified totals.
		</p>
	</section>
{/if}

<style>
	.layout {
		display: grid;
		grid-template-columns: minmax(300px, 360px) 1fr;
		gap: 16px;
		height: max(600px, calc(100vh - var(--header-h) - 32px));
	}
	.panel {
		display: flex;
		flex-direction: column;
		min-height: 0;
	}
	.filters {
		display: grid;
		gap: 14px;
		padding: 16px;
		border-bottom: 1px solid var(--border);
	}
	.row2 {
		display: grid;
		grid-template-columns: 1fr 1fr;
		gap: 10px;
	}
	.totals {
		padding: 16px;
		overflow-y: auto;
		flex: 1;
	}
	h2 {
		margin: 0;
		font-size: 17px;
		line-height: 1.3;
	}
	.meta {
		margin: 4px 0 14px;
		color: var(--muted);
		font-size: 13px;
		text-transform: capitalize;
	}
	.note {
		margin: -6px 0 14px;
		font-size: 13px;
		color: var(--muted);
	}
	.error {
		color: var(--danger);
	}
	.skeleton {
		height: 160px;
		border-radius: 8px;
		background: linear-gradient(90deg, var(--surface-2), var(--surface), var(--surface-2));
		background-size: 200% 100%;
		animation: shimmer 1.2s infinite linear;
	}
	@keyframes shimmer {
		to {
			background-position: -200% 0;
		}
	}
	.map-card {
		position: relative;
		padding: 0;
		overflow: hidden;
		min-height: 0;
	}
	.loading {
		position: absolute;
		top: 12px;
		left: 50%;
		transform: translateX(-50%);
		padding: 6px 14px;
		border-radius: 999px;
		background: var(--surface);
		box-shadow: var(--shadow);
		font-size: 13px;
	}
	.legend {
		position: absolute;
		left: 12px;
		bottom: 12px;
		padding: 6px 10px;
		border-radius: 8px;
		background: color-mix(in srgb, var(--surface) 88%, transparent);
		font-size: 12px;
		color: var(--muted);
		max-width: calc(100% - 120px);
	}
	.table-card {
		margin-top: 16px;
		padding: 16px;
	}
	.disclaimer {
		margin: 12px 0 0;
		font-size: 12.5px;
		color: var(--muted);
	}
	@media (max-width: 900px) {
		.layout {
			grid-template-columns: 1fr;
			height: auto;
		}
		.map-card {
			/* Kentucky is ~2.3:1, so size by width rather than viewport height */
			height: clamp(320px, 85vw, 60vh);
			order: -1;
		}
		.legend {
			display: none;
		}
		.totals {
			overflow: visible;
		}
	}
</style>
