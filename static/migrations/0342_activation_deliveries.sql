CREATE TABLE projects.activation_deliveries (
  subscriber bigint NOT NULL,
  action text NOT NULL,
  stamp timestamptz NOT NULL,
  confirmed boolean NOT NULL DEFAULT false,
  PRIMARY KEY (subscriber, action)
);

CREATE TABLE projects.activation_refresh (
  singleton boolean PRIMARY KEY DEFAULT true CHECK (singleton),
  started_at timestamptz NOT NULL
);
