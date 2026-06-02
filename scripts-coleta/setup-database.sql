
CREATE TABLE IF NOT EXISTS workload_data (
    id          BIGSERIAL PRIMARY KEY,
    data        VARCHAR(100),
    created_at  TIMESTAMP WITHOUT TIME ZONE
);

INSERT INTO workload_data (data, created_at)
SELECT 'benchmark-payload', NOW()
WHERE NOT EXISTS (SELECT 1 FROM workload_data WHERE id = 1);

ALTER SYSTEM SET max_connections = 300;

\echo 'Setup concluido. Reinicie o container para aplicar max_connections.'
\echo 'Verifique:'
\echo '  docker restart postgres-test'
\echo '  docker exec postgres-test psql -U testuser -d testdb -c "SHOW max_connections;"'
