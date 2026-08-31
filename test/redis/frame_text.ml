module Writer = Meepo_redis.Writer.Make (Buffer)

let to_string frame =
  let buffer = Buffer.create 64 in
  Writer.write buffer frame;
  Buffer.contents buffer
