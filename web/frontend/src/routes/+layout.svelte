<script lang="ts">
	import '../app.css';
	import { page } from '$app/state';

	let { children } = $props();

	const tabs = [
		{ href: '/elections', label: 'Elections' },
		{ href: '/legislation', label: 'Legislation' },
		{ href: '/fundraising', label: 'Fundraising' }
	];
</script>

<header>
	<a class="brand" href="/elections" aria-label="Kentucky Political Data home">
		<img class="logo" src="/kpd-logo.png" alt="" width="40" height="40" />
		<span class="name">Kentucky Political Data</span>
	</a>
	<nav aria-label="Sections">
		{#each tabs as t (t.label)}
			{#if t.href}
				<a href={t.href} aria-current={page.url.pathname.startsWith(t.href) ? 'page' : undefined}>{t.label}</a>
			{:else}
				<span class="soon" title="Coming soon">{t.label}</span>
			{/if}
		{/each}
	</nav>
</header>

<main>
	{@render children()}
</main>

<footer>
	<span>Created by Robert Kahne · Available for consulting · <a href="mailto:rkahne@gmail.com">rkahne@gmail.com</a></span>
	<span>Notice something missing? Email me! · <a href="https://account.venmo.com/pay?recipients=robert-kahne" target="_blank" rel="noopener">Tip on Venmo</a></span>
</footer>

<style>
	header {
		position: sticky;
		top: 0;
		z-index: 30;
		display: flex;
		align-items: center;
		gap: 24px;
		height: var(--header-h);
		padding: 0 20px;
		background: var(--surface);
		border-bottom: 1px solid var(--border);
	}
	.brand {
		display: flex;
		align-items: center;
		gap: 10px;
		font-weight: 700;
		color: var(--text);
		text-decoration: none;
		white-space: nowrap;
	}
	.logo {
		width: 40px;
		height: 40px;
		border-radius: 50%;
		flex: none;
	}
	.name {
		color: var(--text);
		font-size: 16px;
		letter-spacing: -0.01em;
	}
	nav {
		display: flex;
		gap: 4px;
		overflow-x: auto;
		scrollbar-width: none;
	}
	nav a,
	nav .soon {
		padding: 6px 12px;
		border-radius: 8px;
		font-size: 14px;
		white-space: nowrap;
		text-decoration: none;
		color: var(--muted);
	}
	nav a:hover {
		background: var(--surface-2);
		color: var(--text);
	}
	nav a[aria-current='page'] {
		background: var(--accent-soft);
		color: var(--accent);
		font-weight: 600;
	}
	nav .soon {
		opacity: 0.5;
		cursor: default;
	}
	main {
		padding: 16px 20px;
	}
	footer {
		display: flex;
		flex-wrap: wrap;
		justify-content: space-between;
		gap: 8px;
		padding: 16px 20px 24px;
		font-size: 13px;
		color: var(--muted);
	}
	@media (max-width: 720px) {
		header {
			gap: 12px;
			padding: 0 12px;
		}
		.brand .name {
			display: none;
		}
		main {
			padding: 12px;
		}
	}
</style>
