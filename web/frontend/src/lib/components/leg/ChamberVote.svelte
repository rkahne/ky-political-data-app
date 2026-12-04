<script lang="ts">
	import { VOTE_LABEL, type MemberVote, type VoteCode, type VoteSummaryRow } from '#lib/legislation.ts';
	import VoteBadge from './VoteBadge.svelte';

	interface Props {
		chamber: string;
		summary: VoteSummaryRow[];
		members: MemberVote[];
		year: number;
	}
	let { chamber, summary, members, year }: Props = $props();

	let show = $state<'all' | VoteCode>('all');
	let party = $state<'all' | 'Democratic' | 'Republican' | 'Other'>('all');
	const partyOf = (m: MemberVote) => (m.party === 'Democratic' || m.party === 'Republican' ? m.party : 'Other');
	const total = $derived(summary.reduce((n, r) => n + r.total, 0));
	const yea = $derived(summary.find((r) => r.vote === 'YEA')?.total ?? 0);
	const nay = $derived(summary.find((r) => r.vote === 'NAY')?.total ?? 0);
	const hasOther = $derived(summary.some((r) => r.Other > 0));
	const visible = $derived(
		members.filter((m) => (show === 'all' || m.vote === show) && (party === 'all' || partyOf(m) === party))
	);
</script>

<section class="card chamber">
	<header>
		<h2>{chamber}</h2>
		<span class="tally"><strong class="yea">{yea}</strong> – <strong class="nay">{nay}</strong></span>
	</header>

	<div class="bar" role="img" aria-label="{yea} yea, {nay} nay, {total - yea - nay} other">
		<span class="seg yea-bg" style:flex={yea}></span>
		<span class="seg nay-bg" style:flex={nay}></span>
		<span class="seg other-bg" style:flex={total - yea - nay}></span>
	</div>

	<table class="list-table summary">
		<thead>
			<tr>
				<th>Vote</th>
				<th class="num">Dem</th>
				<th class="num">Rep</th>
				{#if hasOther}<th class="num" title="Members missing from the legislator roster">Unknown</th>{/if}
				<th class="num">Total</th>
			</tr>
		</thead>
		<tbody>
			{#each summary as r (r.vote)}
				<tr>
					<td>{VOTE_LABEL[r.vote]}</td>
					<td class="num party-Democratic">{r.Democratic}</td>
					<td class="num party-Republican">{r.Republican}</td>
					{#if hasOther}<td class="num">{r.Other}</td>{/if}
					<td class="num"><strong>{r.total}</strong></td>
				</tr>
			{/each}
		</tbody>
	</table>

	<div class="member-head">
		<span class="label">Members</span>
		<div class="member-filters">
			<select class="control small" bind:value={party} aria-label="Filter {chamber} members by party">
				<option value="all">All parties</option>
				<option value="Democratic">Democrats</option>
				<option value="Republican">Republicans</option>
				{#if hasOther}<option value="Other">Unknown</option>{/if}
			</select>
			<select class="control small" bind:value={show} aria-label="Filter {chamber} members by vote">
				<option value="all">All votes ({members.length})</option>
				{#each summary as r (r.vote)}
					<option value={r.vote}>{VOTE_LABEL[r.vote]} ({r.total})</option>
				{/each}
			</select>
		</div>
	</div>
	<ul class="members">
		{#each visible as m (m.id)}
			<li>
				{#if m.name}
					<a class="party-{m.party}" href="/legislation/{year}/legislators/{m.id}">{m.name}</a>
					<span class="muted dist">{m.party?.[0] ?? ''}-{m.district}</span>
				{:else}
					<span class="muted">Unknown member #{m.id}</span>
				{/if}
				<VoteBadge vote={m.vote} />
			</li>
		{:else}
			<li class="muted">No members match.</li>
		{/each}
	</ul>
</section>

<style>
	.chamber {
		padding: 16px;
	}
	header {
		display: flex;
		justify-content: space-between;
		align-items: baseline;
	}
	h2 {
		margin: 0;
		font-size: 17px;
	}
	.tally {
		font-size: 20px;
		font-variant-numeric: tabular-nums;
	}
	.yea {
		color: var(--yea);
	}
	.nay {
		color: var(--nay);
	}
	.bar {
		display: flex;
		height: 8px;
		margin: 10px 0 14px;
		border-radius: 4px;
		overflow: hidden;
		background: var(--surface-2);
	}
	.yea-bg {
		background: var(--yea);
	}
	.nay-bg {
		background: var(--nay);
	}
	.other-bg {
		background: var(--border);
	}
	.summary .num {
		text-align: right;
	}
	.member-head {
		display: flex;
		justify-content: space-between;
		align-items: center;
		margin: 16px 0 6px;
	}
	.member-filters {
		display: flex;
		gap: 6px;
	}
	.member-head .label {
		margin: 0;
	}
	.control.small {
		width: auto;
		height: 30px;
		font-size: 13px;
	}
	.members {
		list-style: none;
		margin: 0;
		padding: 0;
		max-height: 420px;
		overflow-y: auto;
		columns: 2;
		column-gap: 16px;
		font-size: 13.5px;
	}
	.members li {
		display: flex;
		align-items: center;
		gap: 6px;
		padding: 3px 0;
		break-inside: avoid;
	}
	.members a {
		text-decoration: none;
	}
	.members a:hover {
		text-decoration: underline;
	}
	.dist {
		font-size: 12px;
		margin-right: auto;
	}
	@media (max-width: 520px) {
		.members {
			columns: 1;
		}
	}
</style>
