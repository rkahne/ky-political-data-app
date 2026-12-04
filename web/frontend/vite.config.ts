import adapter from '@sveltejs/adapter-static';
import { sveltekit } from '@sveltejs/kit/vite';
import { defineConfig } from 'vite';

export default defineConfig({
	plugins: [
		// SvelteKit 3: config lives here (svelte.config.js is no longer supported).
		// Static SPA build; nginx serves build/ and proxies /api to FastAPI.
		sveltekit({ adapter: adapter({ fallback: '200.html' }) })
	],
	server: {
		// Dev: forward API + tile requests to uvicorn (web/api)
		proxy: { '/api': 'http://127.0.0.1:8000' }
	}
});
