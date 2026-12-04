<script lang="ts">
	import { titleCase } from '#lib/format.ts';

	interface Props {
		/** All counties that have results for the chosen election */
		options: string[];
		/** Selected counties; empty = all */
		selected: string[];
		onchange: (counties: string[]) => void;
	}
	let { options, selected, onchange }: Props = $props();

	let open = $state(false);
	let query = $state('');
	let draft = $state<Set<string>>(new Set());

	const visible = $derived(options.filter((c) => c.includes(query.toLowerCase().trim())));
	const summary = $derived(
		options.length === 1
			? `${titleCase(options[0])} County`
			: selected.length === 0 || selected.length === options.length
				? `All counties (${options.length})`
				: selected.length <= 2
					? selected.map(titleCase).join(', ')
					: `${selected.length} of ${options.length} counties`
	);

	function toggleOpen() {
		open = !open;
		if (open) {
			draft = new Set(selected.length ? selected : options);
			query = '';
		}
	}

	function toggle(c: string) {
		const next = new Set(draft);
		next.has(c) ? next.delete(c) : next.add(c);
		draft = next;
	}

	function apply() {
		open = false;
		// "all" is represented as an empty list so URLs stay short
		onchange(draft.size === options.length || draft.size === 0 ? [] : options.filter((c) => draft.has(c)));
	}
</script>

<div class="county-picker">
	<button class="control trigger" onclick={toggleOpen} aria-expanded={open} disabled={!options.length}>
		<span>{summary}</span><span aria-hidden="true">▾</span>
	</button>
	{#if open}
		<div class="panel card">
			<input class="control" placeholder="Filter counties…" bind:value={query} />
			<div class="bulk">
				<button class="btn" onclick={() => (draft = new Set(options))}>Select all</button>
				<button class="btn" onclick={() => (draft = new Set())}>Select none</button>
			</div>
			<ul>
				{#each visible as c (c)}
					<li>
						<label><input type="checkbox" checked={draft.has(c)} onchange={() => toggle(c)} /> {titleCase(c)}</label>
					</li>
				{/each}
			</ul>
			<div class="actions">
				<button class="btn" onclick={() => (open = false)}>Cancel</button>
				<button class="btn primary" onclick={apply} disabled={draft.size === 0}>
					Show {draft.size === options.length ? 'all' : draft.size}
				</button>
			</div>
		</div>
	{/if}
</div>

<style>
	.county-picker {
		position: relative;
	}
	.trigger {
		display: flex;
		align-items: center;
		justify-content: space-between;
		text-align: left;
		cursor: pointer;
	}
	.panel {
		position: absolute;
		z-index: 20;
		top: calc(100% + 4px);
		left: 0;
		right: 0;
		padding: 8px;
		box-shadow: 0 8px 24px rgb(16 24 40 / 0.18);
	}
	.bulk,
	.actions {
		display: flex;
		gap: 6px;
		margin: 8px 0;
	}
	.actions {
		justify-content: flex-end;
		margin-bottom: 0;
	}
	ul {
		max-height: 260px;
		overflow-y: auto;
		margin: 0;
		padding: 0;
		list-style: none;
		columns: 2;
	}
	li label {
		display: flex;
		gap: 6px;
		align-items: center;
		padding: 2px 0;
		font-size: 13.5px;
		cursor: pointer;
	}
	.primary {
		background: var(--accent);
		border-color: var(--accent);
		color: var(--surface);
		font-weight: 600;
	}
	.primary:hover {
		background: var(--accent);
		opacity: 0.9;
	}
</style>
