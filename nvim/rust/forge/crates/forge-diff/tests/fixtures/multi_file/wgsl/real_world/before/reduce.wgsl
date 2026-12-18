// One summary record per workgroup, including the partially filled last tile.
alias StationId = u32;
alias Height = f32;

const WIDTH: u32 = 64u;
const_assert WIDTH > 0u && (WIDTH & (WIDTH - 1u)) == 0u;

@id(1) override minimum_confidence: f32 = 0.6;

struct Reading {
    station: StationId,
    height: Height,
    confidence: f32,
}

struct Summary {
    lowest: Height,
    highest: Height,
    total: Height,
    count: u32,
}

struct Results {
    accepted: atomic<u32>,
    groups: array<Summary>,
}

@group(0) @binding(0) var<storage, read> readings: array<Reading>;
@group(0) @binding(1) var<storage, read_write> results: Results;
var<workgroup> partial: array<Summary, WIDTH>;

fn combine(a: Summary, b: Summary) -> Summary {
    if a.count == 0u { return b; }
    if b.count == 0u { return a; }
    return Summary(
        min(a.lowest, b.lowest),
        max(a.highest, b.highest),
        a.total + b.total,
        a.count + b.count,
    );
}

fn accumulate(destination: ptr<function, Summary>, reading: Reading) {
    if reading.confidence >= minimum_confidence {
        let value = reading.height;
        *destination = combine(*destination, Summary(value, value, value, 1u));
    }
}

@compute @workgroup_size(WIDTH)
fn summarize(
    @builtin(global_invocation_id) id: vec3u,
    @builtin(local_invocation_index) lane: u32,
    @builtin(workgroup_id) group: vec3u,
) {
    var local: Summary;
    if id.x < arrayLength(&readings) {
        accumulate(&local, readings[id.x]);
    }
    partial[lane] = local;
    workgroupBarrier();

    var stride = WIDTH / 2u;
    loop {
        if lane < stride {
            partial[lane] = combine(partial[lane], partial[lane + stride]);
        }
        workgroupBarrier();
        continuing {
            stride >>= 1u;
            break if stride == 0u;
        }
    }

    if lane == 0u && group.x < arrayLength(&results.groups) {
        results.groups[group.x] = partial[0];
        atomicAdd(&results.accepted, partial[0].count);
    }
}
