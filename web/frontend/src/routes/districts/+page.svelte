<script lang="ts">
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import { session } from '#lib/auth.svelte.ts';
	import type { RaceGroup, RaceOption } from '#lib/api.ts';
	import { DEMO_VARS, dist, type Demographics, type DistrictOptions, type DistrictResults, type TrendPoint } from '#lib/districts.ts';
	import { escapeHtml, fmtInt, fmtMoney, fmtPct, titleCase } from '#lib/format.ts';
	import RacePicker from '#lib/components/RacePicker.svelte';
	import CandidateTotals from '#lib/components/CandidateTotals.svelte';
	import ResultsTable from '#lib/components/ResultsTable.svelte';
	import GeoMap from '#lib/components/districts/GeoMap.svelte';
	import TrendChart from '#lib/components/districts/TrendChart.svelte';

	type Tab = 'elections' | 'demographics';

	let options = $state<DistrictOptions | null>(null);
	let error = $state<string | null>(null);
	let dtype = $state('');
	let num = $state('');
	let tab = $state<Tab>('elections');

	// elections
	let years = $state<{ year: number; elections: string[] }[]>([]);
	let year = $state<number | null>(null);
	let election = $state('general');
	let groups = $state<RaceGroup[]>([]);
	let choice = $state<RaceOption | null>(null);
	let results = $state<DistrictResults | null>(null);
	let trend = $state<{ president: TrendPoint[]; house: TrendPoint[] } | null>(null);
	let trendRace = $state<'president' | 'house'>('president');
	let trendMode = $state<'share' | 'diff'>('share');
	let loading = $state(false);

	// demographics
	let demo = $state<Demographics | null>(null);
	let demoVar = $state<(typeof DEMO_VARS)[number]['key']>('pct_white');

	const label = $derived(`${dtype} ${num}`);
	const canElections = $derived(options?.sections.includes('district_elections') ?? false);
	const canDemo = $derived(options?.sections.includes('district_demographics') ?? false);
	const types = $derived(Object.keys(options?.districts ?? {}));

	// ---- bootstrapping ---------------------------------------------------------------
	$effect(() => {
		if (session.loaded && !session.user) goto(`/login?next=${encodeURIComponent(page.url.pathname + page.url.search)}`);
	});
	$effect(() => {
		if (session.user && !options) init();
	});

	async function init() {
		try {
			options = await dist.options();
		} catch (e) {
			error = (e as Error).message;
			return;
		}
		const p = page.url.searchParams;
		const t = p.get('type') ?? '';
		dtype = options.districts[t] ? t : (types[0] ?? '');
		const n = p.get('n') ?? '';
		num = options.districts[dtype]?.includes(n) ? n : (options.districts[dtype]?.[0] ?? '');
		const wantTab = p.get('tab') as Tab | null;
		tab = wantTab === 'demographics' && canDemo ? 'demographics' : canElections ? 'elections' : 'demographics';
		if (p.get('var')) demoVar = p.get('var') as typeof demoVar;
		await loadDistrict({ year: Number(p.get('year')) || null, election: p.get('election'), race: p.get('race'), party: p.get('party') });
	}

	function syncUrl() {
		const q = new URLSearchParams({ type: dtype, n: num, tab });
		if (tab === 'elections') {
			if (year) q.set('year', String(year));
			q.set('election', election);
			if (choice) q.set('race', choice.race);
			if (choice?.party) q.set('party', choice.party);
		} else q.set('var', demoVar);
		goto(`?${q}`, { state: {}, shallow: true, replace: true });
	}

	async function loadDistrict(want?: { year: number | null; election: string | null; race: string | null; party: string | null }) {
		if (!dtype || !num) return;
		error = null;
		results = null;
		trend = null;
		demo = null;
		if (tab === 'elections' && canElections) {
			loading = true;
			try {
				[years, trend] = await Promise.all([dist.years(dtype, num), dist.trend(dtype, num)]);
				year = want?.year && years.some((y) => y.year === want.year) ? want.year : (years[0]?.year ?? null);
				const avail = years.find((y) => y.year === year)?.elections ?? [];
				election = want?.election && avail.includes(want.election) ? want.election : avail.includes('general') ? 'general' : (avail[0] ?? 'general');
				await loadRaces(want?.race ? { race: want.race, party: want.party } : undefined);
			} catch (e) {
				error = (e as Error).message;
			} finally {
				loading = false;
			}
		} else if (tab === 'demographics' && canDemo) {
			loading = true;
			try {
				demo = await dist.demographics(dtype, num);
			} catch (e) {
				error = (e as Error).message;
			} finally {
				loading = false;
			}
		}
		syncUrl();
	}

	async function loadRaces(want?: { race: string; party: string | null }) {
		if (!year) return;
		groups = await dist.races(dtype, num, year, election);
		const opts = groups.flatMap((g) => g.options);
		const prev = want ?? (choice ? { race: choice.race, party: choice.party } : null);
		choice =
			(prev && (opts.find((o) => o.race === prev.race && o.party === (prev.party ?? null)) ?? opts.find((o) => o.race === prev.race))) ||
			opts[0] ||
			null;
		await loadResults();
	}

	async function loadResults() {
		if (!year || !choice) return;
		loading = true;
		try {
			results = await dist.results(dtype, num, year, election, choice.race, choice.party);
		} catch (e) {
			error = (e as Error).message;
			results = null;
		} finally {
			loading = false;
		}
		syncUrl();
	}

	function setType(t: string) {
		dtype = t;
		num = options?.districts[t]?.[0] ?? '';
		loadDistrict();
	}
	function setNum(n: string) {
		num = n;
		loadDistrict(choice ? { year, election, race: choice.race, party: choice.party } : undefined);
	}
	function setTab(t: Tab) {
		tab = t;
		loadDistrict();
	}
	async function setYear(y: number) {
		year = y;
		const avail = years.find((x) => x.year === y)?.elections ?? [];
		if (!avail.includes(election)) election = avail.includes('general') ? 'general' : avail[0];
		loading = true;
		try {
			await loadRaces();
		} finally {
			loading = false;
		}
	}
	async function setElection(e: string) {
		election = e;
		await loadRaces();
	}

	// ---- maps ---------------------------------------------------------------------------
	const precinctFills = $derived(Object.fromEntries((results?.precincts ?? []).map((p) => [p.id, p.fill])));
	const precinctById = $derived(new Map((results?.precincts ?? []).map((p) => [p.id, p])));
	function precinctTip(id: string): string | null {
		const u = precinctById.get(id);
		if (!u) return null;
		const rows = Object.entries(u.votes)
			.sort((a, b) => b[1] - a[1])
			.map(([n, v]) => `<tr${n === u.winner ? ' class="win"' : ''}><td>${escapeHtml(titleCase(n))}</td><td class="num">${fmtInt(v)}</td><td class="num">${fmtPct(u.total ? v / u.total : null)}</td></tr>`)
			.join('');
		return `<div class="tip"><strong>Precinct ${escapeHtml(u.precinct)}</strong><table>${rows}</table><div class="tip-total">${fmtInt(u.total)} votes</div></div>`;
	}

	const RAMP = { light: ['#cde2fb', '#86b6ef', '#5598e7', '#256abf', '#104281'], dark: ['#184f95', '#256abf', '#3987e5', '#6da7ec', '#9ec5f4'] };
	const ramp = typeof matchMedia !== 'undefined' && matchMedia('(prefers-color-scheme: dark)').matches ? RAMP.dark : RAMP.light;
	const varSpec = $derived(DEMO_VARS.find((v) => v.key === demoVar)!);
	const fmtVar = (v: number | null | undefined) =>
		v == null ? '—' : varSpec.kind === 'pct' ? fmtPct(v) : varSpec.kind === 'usd' ? fmtMoney(v) : v.toFixed(1);
	const demoValues = $derived(
		(demo?.blockgroups.features ?? []).map((f) => [String(f.id), f.properties[demoVar] as number | null] as const).filter(([, v]) => v != null && isFinite(v as number)) as [string, number][]
	);
	const breaks = $derived.by(() => {
		const v = demoValues.map(([, x]) => x).sort((a, b) => a - b);
		if (!v.length) return [] as number[];
		return [0.2, 0.4, 0.6, 0.8, 1].map((q) => v[Math.min(v.length - 1, Math.ceil(q * v.length) - 1)]);
	});
	const demoFills = $derived(Object.fromEntries(demoValues.map(([id, v]) => [id, ramp[Math.max(0, breaks.findIndex((b) => v <= b))]])));
	const bgById = $derived(new Map((demo?.blockgroups.features ?? []).map((f) => [String(f.id), f.properties])));
	function demoTip(id: string): string | null {
		const p = bgById.get(id);
		if (!p) return null;
		return `<strong>Block group ${escapeHtml(id)}</strong><br>${escapeHtml(varSpec.label)}: <strong>${fmtVar(p[demoVar] as number)}</strong><br><span class="muted">${fmtPct(p.share_in_district as number, 0)} of this block group is in the district</span>`;
	}
</script>

<svelte:head><title>{label ? `${label} · ` : ''}Districts · Kentucky Political Data</title></svelte:head>

{#if !session.user}
	<p class="muted">Checking your sign-in…</p>
{:else if error && !options}
	<p class="error" role="alert">{error}</p>
{:else if options && !types.length}
	<section class="card empty">
		<h1 class="page-title">No districts assigned</h1>
		<p class="muted">Your account doesn't have any districts yet. Email <a href="mailto:rkahne@gmail.com">rkahne@gmail.com</a> to request access.</p>
	</section>
{:else if options}
	<div class="head">
		<div class="pick">
			<label class="label" for="dt">District type</label>
			<select id="dt" class="control" value={dtype} onchange={(e) => setType(e.currentTarget.value)}>
				{#each types as t (t)}<option value={t}>{t}</option>{/each}
			</select>
		</div>
		<div class="pick narrow">
			<label class="label" for="dn">District</label>
			<select id="dn" class="control" value={num} onchange={(e) => setNum(e.currentTarget.value)}>
				{#each options.districts[dtype] ?? [] as n (n)}<option value={n}>{n}</option>{/each}
			</select>
		</div>
		<h1 class="title">{label} <span class="muted">· Jefferson County</span></h1>
	</div>

	<nav class="subnav" aria-label="District sections">
		{#if canElections}<button aria-current={tab === 'elections' ? 'page' : undefined} onclick={() => setTab('elections')}>Elections</button>{/if}
		{#if canDemo}<button aria-current={tab === 'demographics' ? 'page' : undefined} onclick={() => setTab('demographics')}>Demographics</button>{/if}
	</nav>

	{#if error}<p class="error" role="alert">{error}</p>{/if}

	{#if tab === 'elections' && canElections}
		<div class="controls">
			<div>
				<label class="label" for="yr">Year</label>
				<select id="yr" class="control" value={year} onchange={(e) => setYear(Number(e.currentTarget.value))}>
					{#each years as y (y.year)}<option value={y.year}>{y.year}</option>{/each}
				</select>
			</div>
			<div>
				<span class="label">Election</span>
				<div class="segmented" role="group" aria-label="Election type">
					{#each ['general', 'primary'] as e (e)}
						<button aria-pressed={election === e} disabled={!years.find((y) => y.year === year)?.elections.includes(e)} onclick={() => setElection(e)}>{titleCase(e)}</button>
					{/each}
				</div>
			</div>
			<div class="race">
				<span class="label">Race</span>
				<RacePicker {groups} selected={choice} onselect={(o) => { choice = o; loadResults(); }} />
			</div>
		</div>

		<div class="grid">
			<section class="card mapcard">
				<GeoMap data={results?.shapes ?? null} fills={precinctFills} tooltip={precinctTip} />
				{#if loading}<div class="loading">Loading…</div>{/if}
			</section>
			<section class="card">
				<h2>{choice?.label ?? 'Results'}</h2>
				<p class="muted small">{year} {election} · precincts in {label}</p>
				{#if results}<CandidateTotals candidates={results.candidates} />{/if}
			</section>
		</div>

		{#if trend}
			<section class="card block">
				<div class="trend-head">
					<h2>Democratic vote share</h2>
					<div class="segmented" role="group" aria-label="Race">
						<button aria-pressed={trendRace === 'president'} onclick={() => (trendRace = 'president')}>President</button>
						<button aria-pressed={trendRace === 'house'} onclick={() => (trendRace = 'house')}>U.S. House</button>
					</div>
					<div class="segmented" role="group" aria-label="View">
						<button aria-pressed={trendMode === 'share'} onclick={() => (trendMode = 'share')}>Share</button>
						<button aria-pressed={trendMode === 'diff'} onclick={() => (trendMode = 'diff')}>Gap vs. benchmarks</button>
					</div>
				</div>
				<p class="muted small">Democratic share of the two-party (D + R) vote. District uses the precinct lines in effect each year.</p>
				<TrendChart points={trend[trendRace]} {label} mode={trendMode} />
			</section>
		{/if}

		{#if results}
			<section class="card block"><ResultsTable {results} level="precinct" /></section>
		{/if}
	{:else if tab === 'demographics' && canDemo}
		{#if demo}
			<section class="tiles">
				<div class="tile"><span>Population</span><strong>{fmtInt(demo.population ?? 0)}</strong></div>
				<div class="tile"><span>Median age</span><strong>{demo.median_age?.toFixed(1) ?? '—'}</strong><em>Kentucky {demo.kentucky.median_age?.toFixed(1) ?? '—'}</em></div>
				<div class="tile"><span>Median household income</span><strong>{fmtMoney(demo.median_income)}</strong><em>Kentucky {fmtMoney(demo.kentucky.median_income)}</em></div>
			</section>
			<div class="grid">
				<section class="card mapcard">
					<div class="mapbar">
						<label class="label" for="dv">Map</label>
						<select id="dv" class="control" bind:value={demoVar} onchange={syncUrl}>
							{#each DEMO_VARS as v (v.key)}<option value={v.key}>{v.label}</option>{/each}
						</select>
					</div>
					<GeoMap data={demo.blockgroups} fills={demoFills} tooltip={demoTip} height="420px" />
					<div class="legend">
						{#each breaks as b, i (i)}<span><i style:background={ramp[i]}></i>{i === 0 ? '≤ ' : ''}{fmtVar(b)}</span>{/each}
					</div>
				</section>
				<section class="card">
					<h2>Race &amp; ethnicity</h2>
					{@render demoTable(demo.race)}
					<h2 class="h2b">Education (age 25+)</h2>
					{@render demoTable(demo.education)}
				</section>
			</div>
			<p class="muted small note">ACS 2023 5-year estimates, apportioned to the district by the share of each census block group inside it.</p>
		{:else if loading}
			<p class="muted">Loading…</p>
		{/if}
	{/if}
{/if}

{#snippet demoTable(rows: { label: string; count: number; share: number | null; kentucky: number | null }[])}
	<table class="list-table">
		<thead><tr><th></th><th class="num">District</th><th class="num">Share</th><th class="num">Kentucky</th></tr></thead>
		<tbody>
			{#each rows as r (r.label)}
				<tr><td>{r.label}</td><td class="num">{fmtInt(r.count)}</td><td class="num">{fmtPct(r.share)}</td><td class="num muted">{fmtPct(r.kentucky)}</td></tr>
			{/each}
		</tbody>
	</table>
{/snippet}

<style>
	.head {
		display: flex;
		gap: 12px;
		align-items: flex-end;
		flex-wrap: wrap;
		margin-bottom: 12px;
	}
	.pick {
		width: 220px;
	}
	.pick.narrow {
		width: 110px;
	}
	.title {
		font-size: 20px;
		margin: 0 0 6px 8px;
	}
	.subnav {
		display: flex;
		gap: 4px;
		border-bottom: 1px solid var(--border);
		margin-bottom: 14px;
	}
	.subnav button {
		all: unset;
		padding: 8px 12px;
		color: var(--muted);
		border-bottom: 2px solid transparent;
		margin-bottom: -1px;
		cursor: pointer;
	}
	.subnav button[aria-current='page'] {
		color: var(--accent);
		border-bottom-color: var(--accent);
		font-weight: 600;
	}
	.controls {
		display: grid;
		grid-template-columns: 120px auto minmax(260px, 1fr);
		gap: 12px;
		align-items: end;
		margin-bottom: 14px;
	}
	.grid {
		display: grid;
		grid-template-columns: minmax(0, 2fr) minmax(280px, 1fr);
		gap: 16px;
	}
	.card {
		padding: 16px;
		min-width: 0;
	}
	.mapcard {
		position: relative;
		padding: 8px;
	}
	.block {
		margin-top: 16px;
	}
	h2 {
		font-size: 16px;
		margin: 0 0 4px;
	}
	.h2b {
		margin-top: 18px;
	}
	.small {
		font-size: 12.5px;
	}
	.loading {
		position: absolute;
		top: 16px;
		left: 50%;
		transform: translateX(-50%);
		background: var(--surface);
		padding: 6px 14px;
		border-radius: 999px;
		box-shadow: var(--shadow);
		font-size: 13px;
	}
	.trend-head {
		display: flex;
		gap: 12px;
		align-items: center;
		flex-wrap: wrap;
	}
	.trend-head h2 {
		margin-right: auto;
	}
	.tiles {
		display: grid;
		grid-template-columns: repeat(3, minmax(0, 1fr));
		gap: 10px;
		margin-bottom: 16px;
	}
	.tile {
		background: var(--surface);
		border: 1px solid var(--border);
		border-radius: var(--radius);
		padding: 12px 14px;
		display: flex;
		flex-direction: column;
	}
	.tile span,
	.tile em {
		font-size: 12px;
		color: var(--muted);
		font-style: normal;
	}
	.tile strong {
		font-size: 24px;
		font-variant-numeric: tabular-nums;
	}
	.mapbar {
		display: flex;
		align-items: center;
		gap: 8px;
		margin: 4px 4px 8px;
	}
	.mapbar .label {
		margin: 0;
	}
	.mapbar select {
		max-width: 260px;
	}
	.legend {
		display: flex;
		flex-wrap: wrap;
		gap: 4px 12px;
		margin: 8px 4px 0;
		font-size: 12px;
		color: var(--muted);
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
	.num {
		text-align: right;
		font-variant-numeric: tabular-nums;
	}
	.list-table th.num {
		text-align: right;
	}
	.error {
		color: var(--danger);
	}
	.empty {
		max-width: 560px;
		padding: 24px;
	}
	.note {
		margin-top: 12px;
	}
	@media (max-width: 900px) {
		.controls,
		.grid,
		.tiles {
			grid-template-columns: 1fr;
		}
	}
</style>
