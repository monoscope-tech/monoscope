const http = require('node:http');
const db = require('mysql2/promise').createPool(process.env.DATABASE_URL);

http.createServer(async (req, res) => {
  const [[{ count }]] = await db.query('select count(*) as count from sessions');
  res.end(`<title>Admin</title><main><h1>Sessions</h1><p>${count} active</p></main>`);
}).listen(Number(process.env.PORT), '127.0.0.1');
