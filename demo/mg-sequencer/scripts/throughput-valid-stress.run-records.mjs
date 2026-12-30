import { makeNdjsonWriter } from "./throughput-valid-stress.create-runtime-sampler.mjs";
import {
  engineEventsPath,
  submitRecordsPath,
} from "./throughput-valid-stress.settings.mjs";

let engineEventWriter = null;

let submitRecordWriter = null;

export const writeEngineEvent = (event, payload = {}) => {
  engineEventWriter?.write({
    event,
    at: new Date().toISOString(),
    ...payload,
  });
};

export const writeSubmitRecord = (record) => {
  submitRecordWriter?.write(record);
};

export const openRunRecords = () => {
  engineEventWriter = makeNdjsonWriter(engineEventsPath);
  submitRecordWriter = makeNdjsonWriter(submitRecordsPath);
};

export const closeRunRecords = async () => {
  if (submitRecordWriter !== null) {
    await submitRecordWriter.close();
    submitRecordWriter = null;
  }
  if (engineEventWriter !== null) {
    await engineEventWriter.close();
    engineEventWriter = null;
  }
};
