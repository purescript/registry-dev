import {
  DeleteObjectCommand,
  DeleteObjectsCommand,
  HeadObjectCommand,
  ListObjectsCommand,
  NotFound,
  PutObjectCommand,
  S3,
} from "@aws-sdk/client-s3";

export const connectImpl = ({ key, secret }, endpoint) =>
  new S3({
    forcePathStyle: false,
    maxAttempts: 1, // The caller owns retries and knows which operations are safe to replay.
    endpoint,
    region: "us-east-1",
    credentials: {
      accessKeyId: key,
      secretAccessKey: secret,
    },
  });

export const listObjectsImpl = async (s3, params, abortSignal) => {
  const data = await s3.send(new ListObjectsCommand(params), { abortSignal });
  return data["Contents"] || [];
};

export const putObjectImpl = (s3, params, abortSignal) =>
  s3.send(new PutObjectCommand(params), { abortSignal });

export const isTransientError = (error) => {
  const status = error.$metadata?.httpStatusCode;
  if (status != null) return status === 408 || status === 429 || (status >= 500 && status < 600);
  return ["TimeoutError", "RequestTimeout", "RequestTimeoutException"].includes(error.name) ||
    ["ECONNRESET", "ECONNREFUSED", "ETIMEDOUT", "EPIPE", "EAI_AGAIN", "EHOSTUNREACH", "ENETUNREACH"].includes(error.code);
};

export const objectExistsImpl = async (s3, params, abortSignal) => {
  try {
    await s3.send(new HeadObjectCommand(params), { abortSignal });
    return true;
  } catch (error) {
    if (error instanceof NotFound && error.$metadata.httpStatusCode === 404) return false;
    throw error;
  }
};

export const deleteObjectImpl = (s3, params, abortSignal) =>
  s3.send(new DeleteObjectCommand(params), { abortSignal });

// Delete all objects in a bucket (lists with pagination, deletes in batches of 1000)
export const deleteAllObjectsImpl = async (s3, params) => {
  let totalDeleted = 0;
  let marker = undefined;

  do {
    // List up to 1000 objects
    const listCommand = new ListObjectsCommand({
      Bucket: params.Bucket,
      Marker: marker,
    });
    const listData = await s3.send(listCommand);
    const contents = listData.Contents || [];

    if (contents.length === 0) break;

    // Delete this batch
    const deleteCommand = new DeleteObjectsCommand({
      Bucket: params.Bucket,
      Delete: {
        Objects: contents.map((obj) => ({ Key: obj.Key })),
        Quiet: true,
      },
    });
    await s3.send(deleteCommand);
    totalDeleted += contents.length;

    // Continue if truncated
    marker = listData.IsTruncated
      ? listData.NextMarker || contents[contents.length - 1]?.Key
      : undefined;
  } while (marker);

  return { deleted: totalDeleted };
};
