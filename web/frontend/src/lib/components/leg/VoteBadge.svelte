<script lang="ts">
	import { VOTE_LABEL, type VoteCode } from '#lib/legislation.ts';
	let { vote }: { vote: VoteCode } = $props();
</script>

<span class="chip" class:ok={vote === 'YEA'} class:bad={vote === 'NAY'}>{VOTE_LABEL[vote] ?? vote}</span>
