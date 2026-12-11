const { Client } = require('pg');

const pgclient = new Client({
    host: process.env.POSTGRES_HOST,
    port: process.env.POSTGRES_PORT,
    user: 'postgres',
    password: 'postgres',
    database: 'postgres'
});


const table = 'CREATE TABLE student(id SERIAL PRIMARY KEY, firstName VARCHAR(40) NOT NULL, lastName VARCHAR(40) NOT NULL, age INT, address VARCHAR(80), email VARCHAR(40))';
const text = 'INSERT INTO student(firstname, lastname, age, address, email) VALUES($1, $2, $3, $4, $5) RETURNING *';
const values = ['Mona the', 'Octocat', 9, '88 Colin P Kelly Jr St, San Francisco, CA 94107, United States', 'octocat@github.com'];

(async () => {
    await pgclient.connect();
    try {
        await pgclient.query(table);
        await pgclient.query(text, values);
        const res = await pgclient.query('SELECT * FROM student');
        console.log(null, res.rows);
    } finally {
        await pgclient.end();
    }
})().catch((err) => { console.error(err); process.exitCode = 1; });
