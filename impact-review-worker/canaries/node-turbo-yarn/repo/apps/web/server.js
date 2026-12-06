const http = require('node:http');
const db = require('mysql2/promise').createPool(process.env.DATABASE_URL);

http.createServer(async (req, res) => {
  if (req.url === '/login') return res.end('<title>Sign in</title><main><h1>Sign in</h1></main>');
  const sid = /(?:^|; )sid=([^;]*)/.exec(req.headers.cookie ?? '')?.[1] ?? '';
  const [rows] = await db.query('select name from sessions where id = ?', [sid]);
  if (!rows.length) return res.writeHead(302, { location: '/login' }).end();
  res.end(`<title>Canary</title><main style="width:600px"><h1>Orders</h1><p>Signed in as ${rows[0].name}</p></main>`);
}).listen(Number(process.env.PORT), '127.0.0.1');
