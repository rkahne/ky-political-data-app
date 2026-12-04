<script lang="ts">
	import type { Sponsor } from '#lib/legislation.ts';

	interface Props {
		sponsors: Sponsor[];
		year: number;
		/** Show at most this many, then "+N more" */
		max?: number;
		links?: boolean;
	}
	let { sponsors, year, max = Infinity, links = true }: Props = $props();

	const known = $derived(sponsors.filter((s) => s.name));
	const unknownCount = $derived(sponsors.length - known.length);
	const shown = $derived(known.slice(0, max));
	const hidden = $derived(known.length - shown.length);
</script>

<span class="sponsors">
	{#each shown as s, i (s.id)}
		{#if links}<a class="party-{s.party}" href="/legislation/{year}/legislators/{s.id}" title={s.chief ? 'Primary sponsor' : undefined}>{s.name}{s.chief ? '★' : ''}</a>{:else}<span class="party-{s.party}">{s.name}{s.chief ? '★' : ''}</span>{/if}{i < shown.length - 1 || hidden || unknownCount ? ', ' : ''}
	{/each}
	{#if hidden}<span class="muted">+{hidden} more</span>{unknownCount ? ', ' : ''}{/if}
	{#if unknownCount}<span class="muted">{unknownCount} unknown member{unknownCount > 1 ? 's' : ''}</span>{/if}
	{#if !sponsors.length}<span class="muted">—</span>{/if}
</span>

<style>
	a {
		text-decoration: none;
	}
	a:hover {
		text-decoration: underline;
	}
</style>
