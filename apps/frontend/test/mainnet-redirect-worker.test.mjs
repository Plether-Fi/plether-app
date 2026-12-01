import assert from 'node:assert/strict';
import test from 'node:test';

import worker, {
  redirectToSepolia,
} from '../mainnet-redirect/_worker.js';

test('redirects the mainnet root to the Sepolia app temporarily without caching', async () => {
  const response = await worker.fetch(
    new Request('https://app.plether.com/')
  );

  assert.equal(response.status, 302);
  assert.equal(response.headers.get('location'), 'https://app.sepolia.plether.com/');
  assert.equal(response.headers.get('cache-control'), 'no-store');
});

test('preserves path and query without allowing a protocol-relative redirect', () => {
  const response = redirectToSepolia(
    new Request('https://app.plether.com//attacker.example/trade?market=ETH')
  );

  assert.equal(response.status, 302);
  assert.equal(
    response.headers.get('location'),
    'https://app.sepolia.plether.com//attacker.example/trade?market=ETH'
  );
});

test('redirects API requests temporarily without permanent caching', () => {
  const response = redirectToSepolia(
    new Request('https://app.plether.com/api/perps/v1/order', {
      method: 'POST',
      body: '{}',
      headers: { 'Content-Type': 'application/json' },
    })
  );

  assert.equal(response.status, 302);
  assert.equal(
    response.headers.get('location'),
    'https://app.sepolia.plether.com/api/perps/v1/order'
  );
  assert.equal(response.headers.get('cache-control'), 'no-store');
});
