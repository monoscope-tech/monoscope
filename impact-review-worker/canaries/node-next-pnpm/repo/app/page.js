import { cookies } from 'next/headers';
import { redirect } from 'next/navigation';
import pg from 'pg';

export const dynamic = 'force-dynamic';
const db = new pg.Pool({ connectionString: process.env.DATABASE_URL });

export default async function Home() {
  const sid = (await cookies()).get('sid')?.value ?? '';
  const { rows } = await db.query('select name from sessions where id = $1', [sid]);
  if (!rows.length) redirect('/login');
  return <main style={{ width: 600 }}><h1>Orders</h1><p>Signed in as {rows[0].name}</p></main>;
}
