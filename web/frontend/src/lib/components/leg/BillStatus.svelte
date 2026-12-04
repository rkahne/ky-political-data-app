<script lang="ts">
	interface Props {
		passed_house: boolean | null;
		passed_senate: boolean | null;
		passed: boolean | null;
		veto: boolean | null;
		/** Which chamber the bill started in, to order the steps */
		origin: 'House' | 'Senate';
	}
	let { passed_house, passed_senate, passed, veto, origin }: Props = $props();

	const house = $derived(!!passed_house);
	const senate = $derived(!!passed_senate);
	const steps = $derived(
		origin === 'House'
			? [
					{ label: 'House', done: house },
					{ label: 'Senate', done: senate }
				]
			: [
					{ label: 'Senate', done: senate },
					{ label: 'House', done: house }
				]
	);
</script>

<span class="status">
	{#each steps as s (s.label)}
		<span class="step" class:done={s.done} title="{s.done ? 'Passed' : 'Not passed'} {s.label}">{s.done ? '✓' : '○'} {s.label}</span>
	{/each}
	{#if passed}<span class="chip ok">Passed both</span>{/if}
	{#if veto}<span class="chip bad">Vetoed</span>{/if}
</span>

<style>
	.status {
		display: inline-flex;
		flex-wrap: wrap;
		gap: 6px 10px;
		align-items: center;
		font-size: 12.5px;
	}
	.step {
		color: var(--muted);
		white-space: nowrap;
	}
	.step.done {
		color: var(--yea);
		font-weight: 600;
	}
</style>
