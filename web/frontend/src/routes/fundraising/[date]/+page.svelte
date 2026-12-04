<script lang="ts">
	import { goto } from '$app/navigation';
	import RacePicker from '#lib/components/RacePicker.svelte';
	import type { RaceGroup, RaceOption } from '#lib/api.ts';
	import { candidateHref } from '#lib/fundraising.ts';
	import { fmtDate, fmtMoney, titleCase } from '#lib/format.ts';

	let { data } = $props();

	const election = $derived(data.elections.find((e) => e.election_date === data.date));
	// Reuse the searchable grouped picker from Elections
	const groups: RaceGroup[] = $derived(
		data.offices.map((g) => ({
			group: g.group,
			options: g.options.map((o) => ({ race: o.office_sought, party: null, label: o.label }))
		}))
	);
	const selected = $derived(
		data.office ? (groups.flatMap((g) => g.options).find((o) => o.race === data.office) ?? null) : null
	);
	const allOffices = $derived(data.offices.flatMap((g) => g.options).sort((a, b) => b.raised - a.raised));
	const officeLabel = $derived(allOffices.find((o) => o.office_sought === data.office)?.label ?? data.office);
	const topRaised = $derived(Math.max(1, ...(data.candidates ?? []).map((c) => c.raised)));

	const officeHref = (o: string) => `/fundraising/${data.date}?office=${encodeURIComponent(o)}`;
	const pick = (o: RaceOption) => goto(officeHref(o.race), { reset: false });
	const location = (l: string | null) => (l ? titleCase(l).replace(/\b(\d+)(St|Nd|Rd|Th)\b/g, (_, n, s) => n + s.toLowerCase()) : '');
</script>

<svelte:head><title>Fundraising · {election?.label ?? data.date} · Kentucky Political Data</title></svelte:head>

<div class="head">
	<div class="ctl">
		<label class="label" for="election">Election</label>
		<select
			id="election"
			class="control"
			value={data.date}
			onchange={(e) => goto(`/fundraising/${e.currentTarget.value}${data.office ? `?office=${encodeURIComponent(data.office)}` : ''}`)}
		>
			{#each data.elections as e (e.election_date)}
				<option value={e.election_date}>{e.label} ({fmtDate(e.election_date, { month: 'short', day: 'numeric', year: 'numeric' })})</option>
			{/each}
		</select>
	</div>
	<div class="ctl wide">
		<span class="label">Office</span>
		<RacePicker {groups} {selected} onselect={pick} />
	</div>
</div>

{#if data.office && data.candidates}
	<nav class="crumbs muted"><a href="/fundraising/{data.date}">{election?.label}</a> › {officeLabel}</nav>
	<h1 class="page-title">{officeLabel}</h1>
	<p class="muted sub">{data.candidates.length} candidates · ranked by money raised</p>
	<section class="card">
		<table class="list-table">
			<thead>
				<tr>
					<th>Candidate</th>
					<th class="c-bar">Raised</th>
					<th class="num">Spent</th>
					<th class="num">Raised − spent</th>
					<th class="num">Contributions</th>
				</tr>
			</thead>
			<tbody>
				{#each data.candidates as c (c.candidate)}
					<tr>
						<td>
							<a class="who" href={candidateHref(data.date, data.office, c.candidate)}>{c.name}</a>
							{#if c.location}<div class="muted small">{location(c.location)}</div>{/if}
						</td>
						<td class="c-bar">
							<div class="bar-cell">
								<span class="bar"><span style:width="{(100 * c.raised) / topRaised}%"></span></span>
								<span class="num">{fmtMoney(c.raised)}</span>
							</div>
						</td>
						<td class="num">{fmtMoney(c.spent)}</td>
						<td class="num">{fmtMoney(c.raised - c.spent)}</td>
						<td class="num">{c.contributions.toLocaleString()}</td>
					</tr>
				{/each}
			</tbody>
		</table>
	</section>
{:else}
	<h1 class="page-title">{election?.label}</h1>
	<p class="muted sub">
		{fmtMoney(election?.raised)} raised by {election?.candidates.toLocaleString()} candidates. Choose an office to compare its candidates.
	</p>
	<section class="card">
		<table class="list-table">
			<thead><tr><th>Office</th><th class="num">Candidates</th><th class="c-bar">Raised</th></tr></thead>
			<tbody>
				{#each allOffices as o (o.office_sought)}
					<tr>
						<td><a href={officeHref(o.office_sought)}>{o.label}</a></td>
						<td class="num">{o.candidates}</td>
						<td class="c-bar">
							<div class="bar-cell">
								<span class="bar"><span style:width="{(100 * o.raised) / allOffices[0].raised}%"></span></span>
								<span class="num">{fmtMoney(o.raised)}</span>
							</div>
						</td>
					</tr>
				{/each}
			</tbody>
		</table>
	</section>
{/if}

<p class="muted note">
	Source: Kentucky Registry of Election Finance (KREF) filings. Transfers out to other committees are excluded from spending.
</p>

<style>
	.head {
		display: flex;
		gap: 16px;
		flex-wrap: wrap;
		margin-bottom: 16px;
	}
	.ctl {
		width: 280px;
	}
	.ctl.wide {
		width: min(460px, 100%);
	}
	.crumbs {
		font-size: 13px;
		margin-bottom: 8px;
	}
	.crumbs a {
		color: inherit;
	}
	.sub {
		margin: 0 0 12px;
	}
	.card {
		padding: 4px 0;
		overflow-x: auto;
	}
	.num {
		text-align: right;
		font-variant-numeric: tabular-nums;
		white-space: nowrap;
	}
	.list-table th.num {
		text-align: right;
	}
	.who {
		font-weight: 600;
		text-decoration: none;
	}
	.small {
		font-size: 12.5px;
	}
	.c-bar {
		width: 38%;
		min-width: 220px;
	}
	.bar-cell {
		display: flex;
		align-items: center;
		gap: 10px;
	}
	.bar {
		flex: 1;
		height: 8px;
		background: var(--surface-2);
		border-radius: 4px;
		overflow: hidden;
	}
	.bar span {
		display: block;
		height: 100%;
		background: #2a78d6;
		border-radius: 0 4px 4px 0;
	}
	@media (prefers-color-scheme: dark) {
		.bar span {
			background: #3987e5;
		}
	}
	.bar-cell .num {
		min-width: 92px;
	}
	.note {
		font-size: 12.5px;
		margin-top: 12px;
	}
	@media (max-width: 720px) {
		.ctl {
			width: 100%;
		}
		.c-bar {
			min-width: 160px;
		}
	}
</style>
