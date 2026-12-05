<script lang="ts">
	import { goto } from '$app/navigation';
	import { page } from '$app/state';
	import { hasDistrictAccess, signIn } from '#lib/auth.svelte.ts';

	let username = $state('');
	let password = $state('');
	let error = $state<string | null>(null);
	let busy = $state(false);

	// Only same-site paths ("/x", never "//evil.com" or "https://...")
	function nextPath(): string | null {
		const n = page.url.searchParams.get('next');
		return n && n.startsWith('/') && !n.startsWith('//') && !n.startsWith('/login') ? n : null;
	}

	async function submit(e: SubmitEvent) {
		e.preventDefault();
		busy = true;
		error = null;
		try {
			const me = await signIn(username, password);
			password = '';
			goto(nextPath() ?? (hasDistrictAccess() ? '/districts' : me.is_admin ? '/admin' : '/elections'));
		} catch (err) {
			error = (err as Error).message;
		} finally {
			busy = false;
		}
	}
</script>

<svelte:head><title>Sign in · Kentucky Political Data</title></svelte:head>

<div class="wrap">
	<form class="card" onsubmit={submit}>
		<img src="/kpd-logo.png" alt="" width="88" height="88" />
		<h1>Sign in</h1>
		<p class="muted">For district reports and other subscriber features.</p>
		<label class="label" for="u">Username</label>
		<input id="u" class="control" autocomplete="username" bind:value={username} required />
		<label class="label" for="p">Password</label>
		<input id="p" class="control" type="password" autocomplete="current-password" bind:value={password} required />
		{#if error}<p class="error" role="alert">{error}</p>{/if}
		<button class="primary" type="submit" disabled={busy || !username || !password}>{busy ? 'Signing in…' : 'Sign in'}</button>
		<p class="muted small">Need access? Email <a href="mailto:rkahne@gmail.com">rkahne@gmail.com</a>.</p>
	</form>
</div>

<style>
	.wrap {
		display: grid;
		place-items: center;
		padding: 40px 0;
	}
	form {
		width: min(380px, 100%);
		padding: 28px;
		display: flex;
		flex-direction: column;
	}
	img {
		align-self: center;
		border-radius: 50%;
		margin-bottom: 8px;
	}
	h1 {
		text-align: center;
		margin: 0;
		font-size: 22px;
	}
	form > p.muted:first-of-type {
		text-align: center;
		margin: 4px 0 20px;
		font-size: 14px;
	}
	.label {
		margin-top: 10px;
	}
	.error {
		color: var(--danger);
		margin: 12px 0 0;
		font-size: 14px;
	}
	.primary {
		margin-top: 18px;
		height: 40px;
		border: 0;
		border-radius: 8px;
		background: var(--accent);
		color: #fff;
		font-weight: 600;
		cursor: pointer;
	}
	.primary:disabled {
		opacity: 0.6;
		cursor: default;
	}
	.small {
		font-size: 13px;
		text-align: center;
		margin: 16px 0 0;
	}
</style>
