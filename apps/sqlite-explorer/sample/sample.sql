-- A small bookshop: sqlite3 bookshop.db < sample.sql
CREATE TABLE authors (
  id INTEGER PRIMARY KEY,
  name TEXT NOT NULL,
  country TEXT
);
CREATE TABLE books (
  id INTEGER PRIMARY KEY,
  author_id INTEGER NOT NULL REFERENCES authors(id),
  title TEXT NOT NULL,
  year INTEGER,
  price REAL NOT NULL DEFAULT 0,
  notes TEXT
);
CREATE TABLE sales (
  id INTEGER PRIMARY KEY,
  book_id INTEGER NOT NULL REFERENCES books(id),
  sold_on TEXT NOT NULL,
  quantity INTEGER NOT NULL
);
CREATE VIEW best_sellers AS
  SELECT b.title, a.name AS author, sum(s.quantity) AS sold
  FROM sales s JOIN books b ON b.id = s.book_id JOIN authors a ON a.id = b.author_id
  GROUP BY b.id ORDER BY sold DESC, b.title;

INSERT INTO authors VALUES
  (1, 'Ursula K. Le Guin', 'United States'),
  (2, 'Jorge Luis Borges', 'Argentina'),
  (3, '村上春樹', 'Japan'),
  (4, 'Stanisław Lem', 'Poland'),
  (5, 'Anonymous', NULL);
INSERT INTO books VALUES
  (1, 1, 'A Wizard of Earthsea', 1968, 9.5, NULL),
  (2, 1, 'The Dispossessed', 1974, 11.0, ''),
  (3, 2, 'Ficciones', 1944, 10.25, 'Short stories' || char(10) || 'in two parts'),
  (4, 3, 'ノルウェイの森', 1987, 12.0, 'Wide characters'),
  (5, 4, 'Solaris', 1961, 8.75, 'A "living" ocean'),
  (6, 4, 'The Cyberiad', 1965, 9.0, NULL),
  (7, 5, 'Beowulf', NULL, 7.5, NULL);
WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 1200)
INSERT INTO sales
  SELECT i, 1 + (i * 3 + i / 5 + i / 11) % 7, date('2026-01-01', (i % 340) || ' days'), 1 + i % 4 FROM n;
