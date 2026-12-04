<script lang="ts">
	import { page } from '$app/state';

	let { children } = $props();
	const outside = $derived(page.url.pathname.startsWith('/fundraising/outside'));
</script>

<nav class="subnav" aria-label="Fundraising">
	<a href="/fundraising" aria-current={outside ? undefined : 'page'}>Candidates</a>
	<a href="/fundraising/outside" aria-current={outside ? 'page' : undefined}>Outside groups</a>
</nav>

{@render children()}

<style>
	.subnav {
		display: flex;
		gap: 4px;
		border-bottom: 1px solid var(--border);
		margin-bottom: 16px;
	}
	.subnav a {
		padding: 8px 12px;
		color: var(--muted);
		text-decoration: none;
		border-bottom: 2px solid transparent;
		margin-bottom: -1px;
	}
	.subnav a:hover {
		color: var(--text);
	}
	.subnav a[aria-current='page'] {
		color: var(--accent);
		border-bottom-color: var(--accent);
		font-weight: 600;
	}
</style>
