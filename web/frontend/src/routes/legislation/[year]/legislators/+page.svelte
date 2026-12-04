<script lang="ts">
	let { data } = $props();

	let query = $state('');
	let party = $state<'all' | 'Democratic' | 'Republican'>('all');

	const filtered = $derived(
		data.legislators.filter(
			(l) =>
				(party === 'all' || l.party === party) &&
				`${l.full_name} ${l.name} district ${l.district}`.toLowerCase().includes(query.toLowerCase().trim())
		)
	);
	const groups = $derived(
		(['House', 'Senate'] as const).map((c) => ({ chamber: c, members: filtered.filter((l) => l.chamber === c) })).filter((g) => g.members.length)
	);
	const isCurrent = $derived(data.year === data.sessions[0].year);
</script>

<svelte:head><title>Legislators · {data.current.session} · Kentucky Political Data</title></svelte:head>

<div class="filters">
	<input class="control" type="search" placeholder="Search by name or district…" bind:value={query} aria-label="Search legislators" />
	<div class="segmented" role="group" aria-label="Party">
		<button aria-pressed={party === 'all'} onclick={() => (party = 'all')}>All</button>
		<button aria-pressed={party === 'Democratic'} onclick={() => (party = 'Democratic')}>Democrats</button>
		<button aria-pressed={party === 'Republican'} onclick={() => (party = 'Republican')}>Republicans</button>
	</div>
</div>

{#if !isCurrent}
	<p class="muted note">
		Only members who still serve are in our legislator roster, so this list may be incomplete for past sessions.
	</p>
{/if}

{#each groups as g (g.chamber)}
	<h2 class="chamber">{g.chamber} <span class="muted">({g.members.length})</span></h2>
	<ul class="grid">
		{#each g.members as l (l.id)}
			<li>
				<a class="card person" href="/legislation/{data.year}/legislators/{l.id}">
					{#if l.image}
						<img src={l.image} alt="" loading="lazy" referrerpolicy="no-referrer" />
					{:else}
						<span class="ph" aria-hidden="true">{l.full_name[0]}</span>
					{/if}
					<span class="who">
						<strong>{l.full_name}</strong>
						<span class="party-{l.party} small">{l.party} · District {l.district}</span>
					</span>
				</a>
			</li>
		{/each}
	</ul>
{:else}
	<p class="muted">No legislators match.</p>
{/each}

<style>
	.filters {
		display: flex;
		gap: 10px;
		flex-wrap: wrap;
		margin-bottom: 8px;
	}
	.filters input {
		max-width: 320px;
	}
	.note {
		font-size: 13px;
	}
	.chamber {
		font-size: 17px;
		margin: 20px 0 10px;
	}
	.grid {
		list-style: none;
		margin: 0;
		padding: 0;
		display: grid;
		grid-template-columns: repeat(auto-fill, minmax(230px, 1fr));
		gap: 10px;
	}
	.person {
		display: flex;
		align-items: center;
		gap: 12px;
		padding: 10px;
		text-decoration: none;
		color: var(--text);
		transition: border-color 0.15s;
	}
	.person:hover {
		border-color: var(--accent);
	}
	img,
	.ph {
		width: 48px;
		height: 60px;
		border-radius: 6px;
		object-fit: cover;
		flex: none;
		background: var(--surface-2);
	}
	.ph {
		display: grid;
		place-items: center;
		font-weight: 700;
		color: var(--muted);
	}
	.who {
		display: flex;
		flex-direction: column;
		min-width: 0;
	}
	.small {
		font-size: 12.5px;
	}
</style>
