-- The input for the AoC {year} puzzle for day {day} was {content}.
create table "input" (
    "year" integer check ("year" >= 120),
    "day" integer check ("day" >= 1 and "day" <= 25),
    "content" text not null,
    primary key ("year", "day")
) without rowid;

-- {number} is a possible part number for an AoC puzzle.
create table "part" ("number" integer primary key);
insert into "part" ("number") values (1), (2);

-- The answer for part {part} of the AoC {year} puzzle for day {day} was {content}.
create table "answer" (
    "year" integer,
    "day" integer,
    "part" integer,
    "content" text not null,
    primary key ("year", "day", "part"),
    foreign key ("year", "day") references "input" ("year", "day"),
    foreign key ("part") references "part" ("number")
) without rowid;

-- At the time corresponding to the Unix timestamp {timestamp}, the user used this
-- script to submit an answer for part {part} of the AoC {year} puzzle for day
-- {day} to the AoC site, and the AoC site responded by saying that the answer was
-- incorrect.
create table "failed_submission" (
    "timestamp" integer,
    "year" integer not null,
    "day" integer not null,
    "part" integer not null,
    primary key ("timestamp"),
    foreign key ("year", "day") references "input" ("year", "day"),
    foreign key ("part") references "part" ("number")
) without rowid;

-- {content} is an example input for the AoC {year} puzzle for day {year}, which
-- can be used for testing. It can be referred to by the name {name}.
create table "test_input" (
    "year" integer,
    "day" integer,
    "name" text,
    "index" integer not null,
    "content" text not null,
    primary key ("year", "day", "name"),
    unique ("year", "day", "index"),
    unique ("year", "day", "content"),
    foreign key ("year", "day") references "input" ("year", "day")
) without rowid;

create table "test_facet" (
    "year" integer,
    "day" integer,
    "name" text,
    "index" integer not null,
    primary key ("year", "day", "name"),
    foreign key ("year", "day") references "input" ("year", "day")                    
) without rowid;

-- {content} is the answer to a question that can be asked about the example input
-- identified by {year}, {day}, {input}. The question is identified by the string
-- {facet}.
create table "test_answer" (
    "year" integer,
    "day" integer,
    "input" text,
    "facet" text,
    "content" text not null,
    primary key ("year", "day", "input", "facet"),
    foreign key ("year", "day", "input")
        references "test_input" ("year", "day", "name") on delete cascade,
    foreign key ("year", "day", "facet")
        references "test_facet" ("year", "day", "name") on delete cascade
) without rowid;

-- The user has used this script to test an answer to part {part} of the AoC {year}
-- puzzle for day {day} using method {method}, and the answer was found to be
-- correct.
create table "method_completed" (
    "method" text,
    "year" integer,
    "day" integer,
    "part" integer,
    primary key ("method", "year", "day", "part"),
    foreign key ("year", "day") references "input" ("year", "day"),
    foreign key ("part") references "part" ("number")
) without rowid;