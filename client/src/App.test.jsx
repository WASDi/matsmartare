import React, { act } from 'react';
import { createRoot } from 'react-dom/client';
import { afterEach, expect, it, vi } from 'vitest';
import App from './App.jsx';

globalThis.IS_REACT_ACT_ENVIRONMENT = true;

let container;
let root;

afterEach(async () => {
  if (root) {
    await act(async () => root.unmount());
  }
  container?.remove();
  container = undefined;
  root = undefined;
  vi.unstubAllGlobals();
});

it('renders the loading state and requests item data', async () => {
  const fetchMock = vi.fn(() => new Promise(() => {}));
  vi.stubGlobal('fetch', fetchMock);

  container = document.createElement('div');
  document.body.appendChild(container);
  root = createRoot(container);

  await act(async () => {
    root.render(<App />);
  });

  expect(container.textContent).toBe('Loading...');
  expect(fetchMock).toHaveBeenCalledTimes(1);
  expect(fetchMock).toHaveBeenCalledWith('everything.json');
});

it('renders the item page after loading data', async () => {
  vi.stubGlobal('fetch', vi.fn(() => Promise.resolve({
    json: () => Promise.resolve({
      items: [],
      categories: [],
      priceChanges: [],
    }),
  })));

  container = document.createElement('div');
  document.body.appendChild(container);
  root = createRoot(container);

  await act(async () => {
    root.render(<App />);
  });

  expect(container.textContent).toContain('Matsmartare');
  expect(container.textContent).toContain('Kategorier...');
});
