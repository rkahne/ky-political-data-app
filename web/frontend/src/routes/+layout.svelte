<script lang="ts">
	import '../app.css';
	import { onMount } from 'svelte';
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import { hasDistrictAccess, refreshSession, session, signOut } from '#lib/auth.svelte.ts';

	let { children } = $props();

	onMount(refreshSession);

	// Public sections, then the ones that need a sign-in (shown only when granted)
	const tabs = $derived([
		{ href: '/elections', label: 'Elections' },
		{ href: '/legislation', label: 'Legislation' },
		{ href: '/fundraising', label: 'Fundraising' },
		...(hasDistrictAccess() ? [{ href: '/districts', label: 'Districts' }] : []),
		...(session.user?.is_admin ? [{ href: '/admin', label: 'Admin' }] : [])
	]);

	let menuOpen = $state(false);
	async function doSignOut() {
		menuOpen = false;
		await signOut();
		goto('/elections');
	}
</script>

<svelte:window onclick={() => (menuOpen = false)} />

<header>
	<a class="brand" href="/elections" aria-label="Kentucky Political Data home">
		<img class="logo" src="/kpd-logo.png" alt="" width="40" height="40" />
		<span class="name">Kentucky Political Data</span>
	</a>
	<nav aria-label="Sections">
		{#each tabs as t (t.href)}
			<a href={t.href} aria-current={page.url.pathname.startsWith(t.href) ? 'page' : undefined}>{t.label}</a>
		{/each}
	</nav>
	<div class="account">
		{#if session.user}
			<button
				class="user"
				aria-haspopup="menu"
				aria-expanded={menuOpen}
				onclick={(e) => {
					e.stopPropagation();
					menuOpen = !menuOpen;
				}}
			>
				<span class="avatar" aria-hidden="true">{session.user.username[0].toUpperCase()}</span>
				<span class="uname">{session.user.username}</span>
			</button>
			{#if menuOpen}
				<div class="menu card" role="menu">
					<div class="who muted">{session.user.is_admin ? 'Administrator' : 'Signed in'}</div>
					<a role="menuitem" href="/account" onclick={() => (menuOpen = false)}>Change password</a>
					<button role="menuitem" onclick={doSignOut}>Sign out</button>
				</div>
			{/if}
		{:else if session.loaded && !page.url.pathname.startsWith('/login')}
			<a class="signin" href="/login?next={encodeURIComponent(page.url.pathname + page.url.search)}">Sign in</a>
		{/if}
	</div>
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
		flex: 1;
	}
	nav a {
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
	.account {
		position: relative;
		flex: none;
	}
	.signin {
		padding: 6px 14px;
		border: 1px solid var(--border);
		border-radius: 8px;
		font-size: 14px;
		text-decoration: none;
		color: var(--text);
		white-space: nowrap;
	}
	.signin:hover {
		border-color: var(--accent);
		color: var(--accent);
	}
	.user {
		display: flex;
		align-items: center;
		gap: 8px;
		border: 0;
		background: none;
		cursor: pointer;
		padding: 4px 6px;
		border-radius: 8px;
	}
	.user:hover {
		background: var(--surface-2);
	}
	.avatar {
		display: grid;
		place-items: center;
		width: 28px;
		height: 28px;
		border-radius: 50%;
		background: var(--accent);
		color: var(--surface);
		font-size: 13px;
		font-weight: 700;
	}
	.uname {
		font-size: 14px;
		max-width: 140px;
		overflow: hidden;
		text-overflow: ellipsis;
		white-space: nowrap;
	}
	.menu {
		position: absolute;
		right: 0;
		top: calc(100% + 6px);
		min-width: 180px;
		padding: 6px;
		display: flex;
		flex-direction: column;
		box-shadow: 0 8px 24px rgb(16 24 40 / 0.18);
	}
	.menu .who {
		font-size: 12px;
		padding: 4px 8px 6px;
	}
	.menu a,
	.menu button {
		all: unset;
		padding: 7px 8px;
		border-radius: 6px;
		font-size: 14px;
		cursor: pointer;
		color: var(--text);
	}
	.menu a:hover,
	.menu button:hover {
		background: var(--surface-2);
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
		.brand .name,
		.uname {
			display: none;
		}
		main {
			padding: 12px;
		}
	}
</style>
