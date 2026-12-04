<script lang="ts">
	import type { RaceGroup, RaceOption } from '#lib/api.ts';

	interface Props {
		groups: RaceGroup[];
		selected: RaceOption | null;
		onselect: (o: RaceOption) => void;
		disabled?: boolean;
	}
	let { groups, selected, onselect, disabled = false }: Props = $props();

	let open = $state(false);
	let query = $state('');
	let active = $state(0);
	let input: HTMLInputElement;
	let list: HTMLUListElement | undefined = $state();

	const terms = $derived(query.toLowerCase().split(/\s+/).filter(Boolean));
	const filtered = $derived(
		groups
			.map((g) => ({
				group: g.group,
				options: g.options.filter((o) => terms.every((t) => o.label.toLowerCase().includes(t)))
			}))
			.filter((g) => g.options.length)
	);
	const flat = $derived(filtered.flatMap((g) => g.options));
	const count = $derived(groups.reduce((n, g) => n + g.options.length, 0));

	function show() {
		if (disabled) return;
		open = true;
		query = '';
		const i = flat.findIndex((o) => same(o, selected));
		active = Math.max(0, i);
		queueMicrotask(() => scrollActive());
	}

	function choose(o: RaceOption) {
		onselect(o);
		open = false;
		query = '';
		input.blur();
	}

	const key = (o: RaceOption) => `${o.race}|${o.party}|${(o.counties ?? []).join(',')}`;
	const same = (a: RaceOption | null, b: RaceOption | null) => !!a && !!b && key(a) === key(b);

	function scrollActive() {
		list?.querySelector<HTMLElement>(`[data-i="${active}"]`)?.scrollIntoView({ block: 'nearest' });
	}

	function onkeydown(e: KeyboardEvent) {
		if (!open && (e.key === 'ArrowDown' || e.key === 'Enter')) return show();
		if (!open) return;
		if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
			e.preventDefault();
			active = (active + (e.key === 'ArrowDown' ? 1 : -1) + flat.length) % Math.max(flat.length, 1);
			queueMicrotask(scrollActive);
		} else if (e.key === 'Enter' && flat[active]) {
			e.preventDefault();
			choose(flat[active]);
		} else if (e.key === 'Escape') {
			open = false;
			input.blur();
		}
	}
</script>

<div class="picker">
	<input
		bind:this={input}
		class="control"
		role="combobox"
		aria-label="Race"
		aria-expanded={open}
		aria-controls="race-list"
		aria-autocomplete="list"
		placeholder={open ? `Search ${count.toLocaleString()} elections…` : 'Choose an election'}
		value={open ? query : (selected?.label ?? '')}
		oninput={(e) => {
			query = e.currentTarget.value;
			active = 0;
		}}
		onfocus={show}
		onclick={() => !open && show()}
		onblur={() => setTimeout(() => (open = false), 120)}
		{onkeydown}
		{disabled}
		title={selected?.label}
	/>
	{#if open}
		<ul id="race-list" role="listbox" bind:this={list}>
			{#each filtered as g (g.group)}
				<li class="group" role="presentation">{g.group}</li>
				{#each g.options as o (key(o))}
					{@const i = flat.indexOf(o)}
					<li
						role="option"
						data-i={i}
						aria-selected={same(o, selected)}
						class:active={i === active}
						onmousedown={(e) => {
							e.preventDefault();
							choose(o);
						}}
						onmousemove={() => (active = i)}
					>
						{o.label}
					</li>
				{/each}
			{:else}
				<li class="empty">No matching elections</li>
			{/each}
		</ul>
	{/if}
</div>

<style>
	.picker {
		position: relative;
	}
	input {
		text-overflow: ellipsis;
	}
	ul {
		position: absolute;
		z-index: 20;
		top: calc(100% + 4px);
		left: 0;
		right: 0;
		max-height: min(420px, 60vh);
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
	li.group {
		position: sticky;
		top: -4px;
		background: var(--surface);
		padding-top: 10px;
		font-size: 11px;
		font-weight: 700;
		letter-spacing: 0.04em;
		text-transform: uppercase;
		color: var(--muted);
		cursor: default;
	}
	li.active {
		background: var(--accent-soft);
	}
	li[aria-selected='true'] {
		font-weight: 600;
		color: var(--accent);
	}
	li.empty {
		color: var(--muted);
		cursor: default;
	}
</style>
