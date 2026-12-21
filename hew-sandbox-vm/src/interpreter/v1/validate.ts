import { fileAcquisition } from "./browser-directory.js";
import { calendarResultFields } from "./calendar.js";
/// Load-time admission for a verified SIR package.
///
/// The package declares what it needs: `runtime_families` names every runtime
/// call family the instruction stream reaches, and `externs` names every
/// declared C-ABI symbol. Admission consumes the same typed host registrations
/// as execution, including resumable operations and required Wasm bridges.
/// An unavailable operation is refused before a single instruction runs.
///
/// The check keys on the declared identity: it never matches a symbol prefix
/// and never reads an instruction stream to guess a capability.

import type { SandboxRejection } from "../types.js";
import type { CheckedPackage } from "../schema-validator.js";
import {
  CRASH_ACTION_ROLE_BY_LEGACY_NAME,
  type VariantShape,
} from "./package.js";
import {
  CODEC_REGISTRATION,
  registrationRefusal,
  resolveExtern,
  resolveOffload,
  resolveRuntime,
  resolveSuspension,
  suspensionRefusal,
  type HostBridges,
  type Refused,
} from "./shims.js";

const UNSUPPORTED = "sandbox.capability.unsupported";

/// The executor can only be constructed after structural/reference checks and
/// the canonical host registration have both accepted the same package.
export class AdmittedPackage {
  private constructor(readonly bytecode: CheckedPackage) {}

  static load(
    pkg: CheckedPackage,
    bridges: HostBridges,
  ): AdmittedPackage | SandboxRejection {
    const admitted = checkAdmission(pkg, bridges);
    return "category" in admitted ? admitted : new AdmittedPackage(admitted);
  }
}

function admitCrashAction(shape: VariantShape): VariantShape | null {
  const actions = Object.entries(CRASH_ACTION_ROLE_BY_LEGACY_NAME);
  if (
    shape.cases.length !== actions.length ||
    shape.cases.some((variant) => variant.fields.length !== 0)
  )
    return null;

  const tags = actions.map(([, role]) => shape.runtime_tags?.[role]);
  if (tags.some((tag) => tag !== undefined)) {
    // Explicit roles are authoritative, including when case names were changed.
    return tags.includes(undefined) || new Set(tags).size !== actions.length
      ? null
      : shape;
  }

  // Legacy v1 dispatch used each case's name at its authored tag.
  const legacyTags = actions.map(
    ([name, role]) =>
      [
        role,
        shape.cases.findIndex((variant) => variant.name === name),
      ] as const,
  );
  if (legacyTags.some(([, tag]) => tag === -1)) return null;
  return {
    ...shape,
    runtime_tags: { ...shape.runtime_tags, ...Object.fromEntries(legacyTags) },
  };
}

function capabilityMessage(capability: string, native: boolean): string {
  const nativeFeatures: Record<string, string> = {
    FileRead: "Filesystem access",
    Tcp: "Network sockets",
    AsyncIo: "Host input and output",
    NativeIo: "Host input and output",
    Read: "Host input and output",
    Accept: "Accepting network connections",
  };
  const features: Record<string, string> = {
    Vector: "This vector operation",
    Map: "This map operation",
    Set: "This set operation",
    "actor.heap_limit": "Per-actor heap limits",
    "actor.ingress_adapter": "Actor ingress adapters",
    "wire.codec": "Wire encoding",
  };
  return native
    ? `${nativeFeatures[capability] ?? "This host capability"} requires native execution.`
    : `${features[capability] ?? "This language or standard-library operation"} is not available in the browser runtime yet.`;
}

function unavailable(capability: string): SandboxRejection {
  return {
    category: "not_implemented",
    code: UNSUPPORTED,
    capability,
    message: capabilityMessage(capability, false),
    span: null,
  };
}

/// The first refusal, or `null` when all operations and bridges are available.
export function admitPackage(
  pkg: CheckedPackage,
  bridges: HostBridges = {},
): SandboxRejection | null {
  const admitted = checkAdmission(pkg, bridges);
  return "category" in admitted ? admitted : null;
}

function checkAdmission(
  pkg: CheckedPackage,
  bridges: HostBridges,
): CheckedPackage | SandboxRejection {
  if (!pkg.entry) {
    return {
      category: "invalid_package",
      code: "sandbox.entry.missing",
      capability: null,
      message: "package declares no entry function",
      span: null,
    };
  }

  const opaqueResources = new Set<number>();
  for (const function_ of pkg.functions) {
    for (const block of function_.blocks) {
      if (block.ops.some((op) => op.op === "actor.ingress_adapter"))
        return unavailable("actor.ingress_adapter");
      if (
        block.term.op === "wire.codec" &&
        (!Number.isSafeInteger(block.term.codec) ||
          block.term.codec < 0 ||
          typeof pkg.codecs?.[block.term.codec] !== "string" ||
          ![0, 1, 2, 3, 4].includes(block.term.format) ||
          !["encode", "decode", "test_input"].includes(block.term.direction))
      )
        return {
          category: "invalid_package",
          code: "sandbox.package.invalid_codec",
          capability: "wire.codec",
          message: "codec call lacks its checked shape or format",
          span: null,
        };
      if (
        block.term.op === "actor.call" &&
        block.term.operation.op === "local_observation" &&
        !["link", "monitor", "unlink", "demonitor"].includes(
          block.term.operation.kind,
        )
      )
        return {
          category: "invalid_package",
          code: "sandbox.package.invalid_observation",
          capability: null,
          message: "actor observation names an unknown operation",
          span: null,
        };
      const term = block.term;
      if (
        term.op === "runtime.call" &&
        pkg.runtime_families[term.family]?.family === "TimestampNow"
      ) {
        const shape =
          term.aggregate_result_shape == null
            ? undefined
            : pkg.aggregates[term.aggregate_result_shape];
        if (
          !shape ||
          shape.builtin !== "Timestamp" ||
          shape.fields.length !== 2
        ) {
          return {
            category: "invalid_package",
            code: "sandbox.package.timestamp_shape",
            capability: "TimestampNow",
            message: "timestamp clock lacks its checked result shape",
            span: null,
          };
        }
      }
      if (term.op === "extern.call") {
        const symbol = pkg.externs[term.extern]?.symbol ?? "";
        const fields = calendarResultFields(symbol);
        if (fields) {
          const shape =
            term.aggregate_result_shape == null
              ? undefined
              : pkg.aggregates[term.aggregate_result_shape];
          if (
            !shape ||
            shape.fields.length !== fields.length ||
            shape.fields.some((field, index) => field !== fields[index])
          ) {
            return {
              category: "invalid_package",
              code: "sandbox.package.calendar_shape",
              capability: symbol,
              message: "calendar operation lacks its checked result shape",
              span: null,
            };
          }
        }
      }
      if (term.op === "timestamp.binary") {
        const both = term.lhs_timestamp && term.rhs_timestamp;
        const validOperation =
          (term.binary_op === "Add" &&
            term.lhs_timestamp !== term.rhs_timestamp) ||
          (term.binary_op === "Subtract" && term.lhs_timestamp);
        const shape =
          term.shape === null ? undefined : pkg.aggregates[term.shape];
        if (
          typeof term.lhs_timestamp !== "boolean" ||
          typeof term.rhs_timestamp !== "boolean" ||
          !validOperation ||
          (both
            ? term.shape !== null
            : !shape ||
              shape.fields.length !== 2 ||
              shape.builtin !== "Timestamp") ||
          term.failures.length !== 1 ||
          term.failures[0]?.trap !== "integer_overflow"
        ) {
          return {
            category: "invalid_package",
            code: "sandbox.package.timestamp_shape",
            capability: "timestamp.binary",
            message:
              "timestamp arithmetic lacks its checked operands, result shape or overflow edge",
            span: null,
          };
        }
      }
      if (
        term.op === "runtime.call" &&
        pkg.runtime_families[term.family]?.family === "BytesDecodeUtf8"
      ) {
        const shapes = term.variant_result_shapes;
        const error = shapes && pkg.aggregates[shapes.error];
        const length = shapes && pkg.variants[shapes.error_len];
        const result =
          term.result_shape === null
            ? undefined
            : pkg.variants[term.result_shape];
        if (
          !error ||
          error.fields.length !== 2 ||
          !length ||
          !result ||
          length.runtime_tags?.OptionSome === undefined ||
          length.runtime_tags?.OptionNone === undefined ||
          result.runtime_tags?.ResultOk === undefined ||
          result.runtime_tags?.ResultErr === undefined
        )
          return {
            category: "invalid_package",
            code: "sandbox.package.variant_result_shapes",
            capability: null,
            message: "UTF-8 decode lacks its checked result carrier",
            span: null,
          };
      }
      if (
        term.op === "extern.call" ||
        (term.op === "suspend" && term.kind === "NativeIo")
      ) {
        const external =
          term.op === "extern.call"
            ? resolveExtern(pkg.externs[term.extern]!)
            : undefined;
        if (term.op === "extern.call" && external?.kind === "opaque") {
          // A raw affine handle has an explicit null release. A resource
          // owns a close slot. Only a bit-copyable ABI value omits both.
          const slot = term.result_resource;
          if (
            term.args.length !== 0 ||
            term.result == null ||
            term.result === "never" ||
            (slot === undefined
              ? term.result.own !== "none"
              : term.result.own !== "owned" ||
                (slot !== null && pkg.resources?.[slot]?.kind !== "opaque"))
          )
            return {
              category: "invalid_package",
              code: "sandbox.package.owner_result",
              capability: null,
              message:
                "opaque constructor result does not match its close slot",
              span: null,
            };
          if (slot != null) opaqueResources.add(slot);
        }
        const acquisition =
          term.op === "suspend"
            ? fileAcquisition(term.detail.operation)
            : external?.kind === "directory" && "release" in external.operation
              ? external.operation
              : undefined;
        if (acquisition) {
          if (term.op === "suspend") {
            const refusal = registrationRefusal(
              { kind: "directory", operation: acquisition },
              bridges,
            );
            if (refusal) return rejectRegistration(refusal);
          }
          const slot =
            term.op === "suspend"
              ? term.detail.result_resource
              : term.result_resource;
          const resource = slot == null ? undefined : pkg.resources?.[slot];
          if (
            (acquisition.action === "stream"
              ? resource?.kind !== "stream"
              : resource?.kind !== "nominal" ||
                resource.release !== acquisition.release) ||
            term.result == null ||
            term.result === "never"
          )
            return {
              category: "invalid_package",
              code: "sandbox.package.owner_result",
              capability: null,
              message:
                "filesystem acquisition lacks its compiler-selected owner release slot",
              span: null,
            };
        }
      }
      if (term.op === "actor.call" && term.operation.op === "timer_schedule") {
        const operation = term.operation;
        const handler = pkg.actors
          ?.find((actor) => actor.id === operation.actor)
          ?.handlers.find(
            (handler) => handler.message_id === operation.message,
          );
        const resource = pkg.resources?.[operation.resource];
        if (
          !handler ||
          handler.streams ||
          (term.args.length !== 5 &&
            !(term.args.length === 6 && term.args[5]?.decision === "borrow")) ||
          !["reject", "declared"].includes(operation.policy) ||
          resource?.kind !== "opaque" ||
          resource.close === undefined ||
          !pkg.functions.some((fn) => fn.id === resource.close)
        )
          return {
            category: "invalid_package",
            code: "sandbox.package.invalid_timer",
            capability: "actor.timer_schedule",
            message:
              "timer schedule lacks its checked handler, timing or admission policy",
            span: null,
          };
        opaqueResources.add(operation.resource);
      }
      if (
        term.op === "actor.call" &&
        term.operation.op === "supervisor_spawn"
      ) {
        const id = term.operation.supervisor;
        const supervisor = pkg.supervisors?.find((layout) => layout.id === id);
        const config =
          term.args.length -
          2 *
            (supervisor?.children.filter((child) => child.set_limit).length ??
              0) -
          2 *
            (supervisor?.children.filter((child) => child.backoff).length ??
              0) -
          (supervisor?.children.filter((child) => child.stop_bound).length ??
            0);
        if (
          !supervisor ||
          config < 0 ||
          supervisor.children.some((child) => {
            if (child.spawn == null) return !child.set_limit;
            const params = pkg.functions.find(
              (fn) => fn.id === child.spawn,
            )?.params;
            return !params || ![config, config + 1].includes(params.length);
          })
        )
          return {
            category: "invalid_package",
            code: "sandbox.package.supervisor_constructor",
            capability: null,
            message:
              "supervisor constructor signature does not match its config",
            span: null,
          };
      }
      if (
        term.op === "actor.call" &&
        (term.operation.op === "supervisor_start" ||
          term.operation.op === "supervisor_replay")
      ) {
        const { spawn, supervisor, child } = term.operation;
        const declaration = pkg.supervisors?.[supervisor]?.children[child];
        const fn = pkg.functions.find((fn) => fn.id === spawn);
        if (
          !fn ||
          fn.params.length !== term.args.length ||
          (term.operation.op === "supervisor_replay" &&
            (declaration?.spawn !== function_.id ||
              declaration.restart === "temporary" ||
              term.result != null)) ||
          !term.args.length ||
          fn.params.slice(1).some((param) => param.managed_type == null)
        )
          return {
            category: "invalid_package",
            code: "sandbox.package.member_constructor",
            capability: null,
            message:
              "supervised start requires a typed constructor for its keys",
            span: null,
          };
      }
      if (term.op === "wire.codec") {
        const refusal = registrationRefusal(CODEC_REGISTRATION, bridges);
        if (refusal) return rejectRegistration(refusal);
      }
      if (term.op === "suspend") {
        if (term.kind === "Offload") {
          // An exclusive resource loan cannot enter a copy-and-abandon
          // host shim, even if the endpoint also has an ordinary shim.
          if (term.inputs.some((input) => input.decision === "borrow_mut"))
            return rejectRegistration({
              kind: "refused",
              category: "native_only",
              capability: "blocking-on",
              description: "Blocking calls on borrowed resources",
            });
          const endpoint = resolveOffload(pkg.externs[term.detail.endpoint]!);
          if (endpoint.kind === "refused") return rejectRegistration(endpoint);
        }
        const registration = resolveSuspension(term);
        if (registration.kind === "refused")
          return rejectRegistration(registration);
        const mandatoryClose = (pkg.resources ?? []).some(
          (resource) => "close" in resource && resource.close === function_.id,
        );
        // An authored close is never cancelled; its entry keeps only the
        // edge on which an exhausted stack fails the call.
        if (
          term.kind === "Safepoint"
            ? (term.cancel == null) !==
              (mandatoryClose && block.id !== function_.entry)
            : term.cancel == null
        )
          return {
            category: "invalid_package",
            code: "sandbox.package.cancellation_ancestry",
            capability: null,
            message:
              "safepoint cancellation ancestry must match its authored close lifecycle",
            span: null,
          };
      }
    }
  }

  for (const [index, resource] of (pkg.resources ?? []).entries()) {
    if (resource.kind === "opaque" && !opaqueResources.has(index))
      return unavailable("resource.opaque_close");
  }

  let variants = pkg.variants;
  for (const actor of pkg.actors ?? []) {
    if (typeof actor.name !== "string" || actor.name.length === 0)
      return {
        category: "invalid_package",
        code: "sandbox.package.actor_name",
        capability: null,
        message: "actor lacks its declared diagnostic name",
        span: null,
      };
    if (actor.crash != null) {
      const action = actor.crash_action;
      if (
        actor.crash_info == null ||
        !pkg.aggregates[actor.crash_info] ||
        actor.crash_kind == null ||
        !pkg.variants[actor.crash_kind] ||
        action == null ||
        !variants[action]
      )
        return {
          category: "invalid_package",
          code: "sandbox.package.crash_hook_shapes",
          capability: null,
          message: "crash hook lacks its exact info, kind or action shape",
          span: null,
        };
      const shape = admitCrashAction(variants[action]);
      if (!shape)
        return {
          category: "invalid_package",
          code: "sandbox.package.crash_action_roles",
          capability: null,
          message:
            "crash hook action lacks distinct Restart, Escalate and GiveUp tags",
          span: null,
        };
      if (shape !== variants[action]) {
        if (variants === pkg.variants) variants = [...pkg.variants];
        variants[action] = shape;
      }
    }
    if (
      actor.handlers.some(
        (handler) =>
          handler.stage != null && handler.stage !== 0 && handler.stage !== 1,
      )
    )
      return {
        category: "invalid_package",
        code: "sandbox.package.invalid_delivery_stage",
        capability: null,
        message: "a delivery must start before or in its handler",
        span: null,
      };
    if (
      actor.handlers.some(
        (handler) =>
          handler.every_ns != null &&
          (!Number.isInteger(handler.every_ns) ||
            handler.every_ns <= 0 ||
            handler.params !== 0 ||
            handler.streams ||
            handler.fallible ||
            !pkg.functions.some(
              (fn) => fn.id === handler.callable && fn.params.length === 1,
            )),
      )
    )
      return {
        category: "invalid_package",
        code: "sandbox.package.invalid_periodic",
        capability: "actor.periodic",
        message:
          "periodic handler lacks its checked interval or zero-argument body",
        span: null,
      };
    if (
      actor.max_heap_bytes != null &&
      (actor.state_type == null || !pkg.managed_types?.length)
    )
      return unavailable("actor.heap_limit");
  }

  for (const supervisor of pkg.supervisors ?? []) {
    const order =
      supervisor.startup_order === undefined
        ? supervisor.children.map((_child, index) => index)
        : supervisor.startup_order;
    if (
      !Array.isArray(order) ||
      supervisor.children.some(
        (child) =>
          child.dependencies !== undefined &&
          (!Array.isArray(child.dependencies) ||
            new Set(child.dependencies).size !== child.dependencies.length),
      )
    )
      return {
        category: "invalid_package",
        code: "sandbox.package.supervisor_startup_order",
        capability: null,
        message:
          "supervisor startup order and dependencies must be arrays of unique children",
        span: null,
      };
    const ranks = new Map(order.map((child, rank) => [child, rank]));
    if (
      order.length !== supervisor.children.length ||
      ranks.size !== order.length ||
      order.some(
        (child) =>
          !Number.isInteger(child) ||
          child < 0 ||
          child >= supervisor.children.length,
      ) ||
      supervisor.children.some((child, index) =>
        (child.dependencies ?? []).some(
          (dependency) =>
            !Number.isInteger(dependency) ||
            dependency < 0 ||
            !ranks.has(dependency) ||
            ranks.get(dependency)! >= ranks.get(index)!,
        ),
      )
    )
      return {
        category: "invalid_package",
        code: "sandbox.package.supervisor_startup_order",
        capability: null,
        message:
          "supervisor startup order must precede each declared dependency",
        span: null,
      };
    if (
      supervisor.children.some((child) =>
        child.spawn == null
          ? !child.set_limit
          : !pkg.functions.some((fn) => fn.id === child.spawn),
      )
    )
      return {
        category: "invalid_package",
        code: "sandbox.package.supervisor_constructor",
        capability: null,
        message: "supervisor child has no constructor callable",
        span: null,
      };
  }

  for (const entry of pkg.runtime_families) {
    const refusal = registrationRefusal(
      resolveRuntime(entry, pkg.actors),
      bridges,
    );
    if (refusal) return rejectRegistration(refusal);
  }

  // A native call can bring in helpers for error handling. Report the
  // required host service even if a missing helper appears first.
  let firstMissingExtern: Refused | undefined;
  for (const entry of pkg.externs) {
    const refusal = registrationRefusal(
      resolveExtern(entry),
      bridges,
      entry.symbol,
    );
    if (!refusal) continue;
    if (refusal.category === "native_only") return rejectRegistration(refusal);
    firstMissingExtern ??= refusal;
  }
  // A socket or cluster operation can introduce an unavailable close
  // routine. Prefer the service the program requested over its cleanup.
  for (const resource of pkg.resources ?? []) {
    if (
      resource.kind === "nominal" &&
      registrationRefusal(
        resolveExtern({ symbol: resource.release ?? "" }),
        bridges,
      )
    )
      return unavailable("resource.external_close");
  }
  if (firstMissingExtern) return rejectRegistration(firstMissingExtern);

  for (const kind of pkg.suspend_kinds) {
    const refusal = suspensionRefusal(kind);
    if (refusal) return rejectRegistration(refusal);
  }

  return variants === pkg.variants ? pkg : { ...pkg, variants };
}

function rejectRegistration(refusal: Refused): SandboxRejection {
  return {
    category: refusal.category,
    code: UNSUPPORTED,
    capability: refusal.capability,
    message:
      refusal.message ??
      (refusal.description !== undefined
        ? `${refusal.description} require native execution.`
        : capabilityMessage(
            refusal.capability.split("::")[0]!,
            refusal.category === "native_only",
          )),
    span: null,
  };
}
