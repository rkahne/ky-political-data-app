<script lang="ts">
	import { page } from '$app/state';
</script>

<div class="card err">
	<h1 class="page-title">{page.status === 404 ? 'Not found' : 'Something went wrong'}</h1>
	<p class="muted">{page.error?.message}</p>
	<p><a href="/elections">Elections</a> · <a href="/legislation">Legislation</a></p>
</div>

<style>
	.err {
		max-width: 560px;
		margin: 40px auto;
		padding: 24px;
	}
</style>
