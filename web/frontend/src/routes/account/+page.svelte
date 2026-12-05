<script lang="ts">
	import { goto } from '$app/navigation';
	import { changePassword, session } from '#lib/auth.svelte.ts';

	let current = $state('');
	let next = $state('');
	let confirm = $state('');
	let error = $state<string | null>(null);
	let done = $state(false);
	let busy = $state(false);

	$effect(() => {
		if (session.loaded && !session.user) goto('/login?next=/account');
	});

	async function submit(e: SubmitEvent) {
		e.preventDefault();
		error = null;
		done = false;
		if (next !== confirm) {
			error = "The new passwords don't match.";
			return;
		}
		busy = true;
		try {
			await changePassword(current, next);
			done = true;
			current = next = confirm = '';
		} catch (err) {
			error = (err as Error).message;
		} finally {
			busy = false;
		}
	}
</script>

<svelte:head><title>Account · Kentucky Political Data</title></svelte:head>

{#if session.user}
	<div class="wrap">
		<form class="card" onsubmit={submit}>
			<h1 class="page-title">Change password</h1>
			<p class="muted">Signed in as <strong>{session.user.username}</strong>. Changing your password signs out your other sessions.</p>
			<label class="label" for="c">Current password</label>
			<input id="c" class="control" type="password" autocomplete="current-password" bind:value={current} required />
			<label class="label" for="n">New password <span class="muted">(10+ characters)</span></label>
			<input id="n" class="control" type="password" autocomplete="new-password" minlength="10" bind:value={next} required />
			<label class="label" for="r">Repeat new password</label>
			<input id="r" class="control" type="password" autocomplete="new-password" bind:value={confirm} required />
			{#if error}<p class="error" role="alert">{error}</p>{/if}
			{#if done}<p class="ok" role="status">Password changed.</p>{/if}
			<button class="primary" type="submit" disabled={busy}>Change password</button>
		</form>
	</div>
{/if}

<style>
	.wrap {
		max-width: 440px;
		margin: 24px auto;
	}
	form {
		padding: 24px;
		display: flex;
		flex-direction: column;
	}
	.label {
		margin-top: 12px;
	}
	.error {
		color: var(--danger);
		font-size: 14px;
	}
	.ok {
		color: var(--yea);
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
</style>
