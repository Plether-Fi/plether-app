// Private service binding. Pages cannot use Workers rate-limit bindings directly.
export default {
  async fetch(request, env) {
    // Missing client metadata shares one budget instead of skipping admission.
    const key = request.headers.get('X-Chart-Client') || 'unknown';
    const { success } = await env.CHART_READS.limit({ key });
    return new Response(null, { status: success ? 204 : 429 });
  },
};
