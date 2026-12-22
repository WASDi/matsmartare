import { expect, it } from 'vitest';
import { formatDate, formatDateTime } from './DateFormatter.js';

const date = new Date(2024, 0, 2, 3, 4);

it('formats a date as yyyy-mm-dd', () => {
  expect(formatDate(date)).toBe('2024-01-02');
});

it('formats a date and time as yyyy-mm-dd HH:MM', () => {
  expect(formatDateTime(date)).toBe('2024-01-02 03:04');
});
