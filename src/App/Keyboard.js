// Web MIDI: 接続した鍵盤の入力を受け取る。onMessage は (状態バイト, データ 1, データ 2)、onDevices はつながっている入力の名前の一覧
export const midiSupported = typeof navigator !== 'undefined' && 'requestMIDIAccess' in navigator;
export const connectMidi = (onMessage) => (onDevices) => (onError) => () => {
  navigator.requestMIDIAccess().then((access) => {
    // 抜き差しのたびに呼び直す (onmidimessage は上書きなので、二重にはならない)
    const attach = () => {
      const inputs = [...access.inputs.values()].filter((i) => i.state !== 'disconnected');
      for (const input of inputs) input.onmidimessage = (e) => onMessage(e.data[0])(e.data[1] ?? 0)(e.data[2] ?? 0)();
      onDevices(inputs.map((i) => i.name || 'MIDI'))();
    };
    access.onstatechange = attach;
    attach();
  }, (e) => onError(String(e?.message || e))());
};
