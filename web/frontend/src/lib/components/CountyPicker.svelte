<script lang="ts">
	// Searchable multi-select: type to filter, Enter/click to add a county as a
	// removable tag, Backspace removes the last one. Empty selection = all counties.
	import { titleCase } from '#lib/format.ts';

	interface Props {
		/** Counties that have results for the chosen election (or contest) */
		options: string[];
		/** Selected counties; empty = all */
		selected: string[];
		onchange: (counties: string[]) => void;
	}
	let { options, selected, onchange }: Props = $props();

	let query = $state('');
	let open = $state(false);
	let active = $state(0);
	let input: HTMLInputElement | undefined = $state();

	const chosen = $derived(new Set(selected));
	const matches = $derived(
		options.filter((c) => !chosen.has(c) && c.includes(query.toLowerCase().trim())).slice(0, 50)
	);

	function set(next: string[]) {
		// Selecting every county is the same as "all"; keep URLs short
		onchange(next.length === options.length ? [] : next);
	}
	function add(c: string) {
		set([...selected, c]);
		query = '';
		active = 0;
		input?.focus();
	}
	const remove = (c: string) => set(selected.filter((x) => x !== c));

	function onkeydown(e: KeyboardEvent) {
		if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
			e.preventDefault();
			open = true;
			active = (active + (e.key === 'ArrowDown' ? 1 : -1) + matches.length) % Math.max(matches.length, 1);
		} else if (e.key === 'Enter' && open && matches[active]) {
			e.preventDefault();
			add(matches[active]);
		} else if (e.key === 'Backspace' && !query && selected.length) {
			remove(selected[selected.length - 1]);
		} else if (e.key === 'Escape') {
			open = false;
		}
	}
</script>

{#if options.length <= 1}
	<div class="control static">{options[0] ? `${titleCase(options[0])} County` : '—'}</div>
{:else}
	<div class="cp">
		<!-- svelte-ignore a11y_click_events_have_key_events, a11y_no_static_element_interactions -->
		<div class="control box" onclick={() => input?.focus()}>
			{#if !selected.length}
				<span class="all">All {options.length}</span>
			{/if}
			{#each selected as c (c)}
				<span class="tag">
					{titleCase(c)}
					<button
						type="button"
						aria-label="Remove {titleCase(c)}"
						onclick={(e) => {
							e.stopPropagation();
							remove(c);
						}}>×</button
					>
				</span>
			{/each}
			<input
				bind:this={input}
				bind:value={query}
				role="combobox"
				aria-label="Add a county"
				aria-expanded={open}
				aria-controls="county-list"
				placeholder={selected.length ? '' : 'or pick counties…'}
				onfocus={() => (open = true)}
				onblur={() => setTimeout(() => (open = false), 120)}
				oninput={() => {
					open = true;
					active = 0;
				}}
				{onkeydown}
			/>
		</div>
		{#if selected.length}
			<button type="button" class="reset" onclick={() => set([])}>All counties</button>
		{/if}
		{#if open && matches.length}
			<ul id="county-list" role="listbox">
				{#each matches as c, i (c)}
					<li
						role="option"
						aria-selected={i === active}
						class:active={i === active}
						onmousedown={(e) => {
							e.preventDefault();
							add(c);
						}}
						onmousemove={() => (active = i)}
					>
						{titleCase(c)}
					</li>
				{/each}
			</ul>
		{/if}
	</div>
{/if}

<style>
	.cp {
		position: relative;
	}
	.static {
		display: flex;
		align-items: center;
		color: var(--muted);
	}
	.box {
		display: flex;
		flex-wrap: wrap;
		align-items: center;
		gap: 4px;
		height: auto;
		min-height: 38px;
		padding: 4px 6px;
		cursor: text;
	}
	.box input {
		flex: 1;
		min-width: 70px;
		border: 0;
		outline: 0;
		background: transparent;
		padding: 2px 4px;
	}
	.all {
		padding: 2px 4px;
		font-weight: 600;
	}
	.tag {
		display: inline-flex;
		align-items: center;
		gap: 2px;
		padding: 1px 2px 1px 8px;
		border-radius: 999px;
		background: var(--accent-soft);
		color: var(--accent);
		font-size: 13px;
		font-weight: 600;
	}
	.tag button {
		border: 0;
		background: none;
		color: inherit;
		cursor: pointer;
		font-size: 15px;
		line-height: 1;
		padding: 0 6px;
		border-radius: 999px;
	}
	.tag button:hover {
		background: color-mix(in srgb, var(--accent) 18%, transparent);
	}
	.reset {
		border: 0;
		background: none;
		color: var(--accent);
		cursor: pointer;
		font-size: 12.5px;
		padding: 4px 0 0;
	}
	.reset:hover {
		text-decoration: underline;
	}
	ul {
		position: absolute;
		z-index: 20;
		top: calc(100% + 4px);
		left: 0;
		right: 0;
		max-height: 260px;
		overflow-y: auto;
		margin: 0;
		padding: 4px;
		list-style: none;
		background: var(--surface);
		border: 1px solid var(--border);
		border-radius: 8px;
		box-shadow: 0 8px 24px rgb(16 24 40 / 0.18);
	}
	li {
		padding: 6px 8px;
		border-radius: 6px;
		font-size: 13.5px;
		cursor: pointer;
	}
	li.active {
		background: var(--accent-soft);
	}
</style>
